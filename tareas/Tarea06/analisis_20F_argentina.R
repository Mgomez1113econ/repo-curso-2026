rm(list = ls())

# =============================================================================
# Empresas argentinas en NYSE: análisis de texto y sentimiento de sus 20-F
# Paquetes clave: edgar, tidytext (tf-idf), Loughran-McDonald (sentimiento)
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
pkgs <- c("edgar", "tidyverse", "tidytext", "httr", "jsonlite",
          "scales", "lubridate", "stopwords", "qdapDictionaries")
faltan <- setdiff(pkgs, rownames(installed.packages()))
if (length(faltan)) install.packages(faltan)
invisible(lapply(pkgs, library, character.only = TRUE))

# La SEC exige identificarse: "Nombre Apellido email@dominio.com"
USERAGENT <- "Mayra Gomez mayraluciaserra@gmail.com"
YEARS     <- 2020:2026          # año de PRESENTACIÓN del 20-F (FY = año - 1)
FORM      <- "20-F"             # emisores extranjeros presentan 20-F, no 10-K

dir.create("output", showWarnings = FALSE)

# ---- 1. Empresas argentinas que cotizan en NYSE -----------------------------
# EDGAR no permite filtrar por país + bolsa de forma directa, así que se parte
# de una lista curada de tickers y se obtiene el CIK desde el archivo oficial
# de la SEC (company_tickers_exchange.json), quedándonos solo con exchange NYSE.
# Excluidas por cotizar en NASDAQ: GGAL (Galicia), CRESY (Cresud), MELI.
tickers_arg <- tribble(
  ~ticker, ~empresa,                         ~sector,
  "YPF",   "YPF",                            "Energía",
  "PAM",   "Pampa Energía",                  "Energía",
  "VIST",  "Vista Energy",                   "Energía",
  "CEPU",  "Central Puerto",                 "Energía",
  "EDN",   "Edenor",                         "Energía",
  "TGS",   "Transportadora de Gas del Sur",  "Energía",
  "BMA",   "Banco Macro",                    "Finanzas",
  "BBAR",  "BBVA Argentina",                 "Finanzas",
  "SUPV",  "Grupo Supervielle",              "Finanzas",
  "TEO",   "Telecom Argentina",              "Telecom",
  "LOMA",  "Loma Negra",                     "Materiales",
  "IRS",   "IRSA",                           "Real estate"
)

res <- GET("https://www.sec.gov/files/company_tickers_exchange.json",
           user_agent(USERAGENT))
j <- fromJSON(content(res, as = "text", encoding = "UTF-8"),
              simplifyVector = FALSE)
sec_tickers <- map_dfr(j$data, function(fila) {
  fila <- lapply(fila, function(v) if (is.null(v)) NA else v)
  setNames(fila, j$fields) |> as_tibble()
}) |> mutate(cik = as.integer(cik))

empresas <- tickers_arg |>
  left_join(
    sec_tickers |> filter(exchange == "NYSE") |>
      select(ticker, cik, nombre_sec = name),
    by = "ticker"
  )

print(empresas)
if (anyNA(empresas$cik)) {
  warning("Tickers sin CIK en NYSE (revisar manualmente): ",
          paste(empresas$ticker[is.na(empresas$cik)], collapse = ", "))
  empresas <- filter(empresas, !is.na(cik))
}
write_csv(empresas, "output/empresas.csv")

# ---- 2. Descarga de 20-F con edgar ------------------------------------------
# getMasterIndex() baja el índice trimestral; getFilings() filtra por CIK/forma
# y, con downl.permit = "y", descarga el texto completo a
# "Edgar filings_full text/Form 20-F/<cik>/".
walk(YEARS, ~ getMasterIndex(.x, useragent = USERAGENT))

filings <- map_dfr(YEARS, function(y) {
  out <- try(getFilings(cik.no = empresas$cik, form.type = FORM,
                        filing.year = y, downl.permit = "y",
                        useragent = USERAGENT), silent = TRUE)
  if (inherits(out, "try-error") || is.null(out)) return(NULL)
  as_tibble(out)
}) |>
  rename_with(~ gsub("\\.", "_", .x)) |>
  mutate(cik = as.integer(cik),
         date_filed = as.Date(date_filed),
         acc = str_remove_all(accession_number, "-")) |>
  distinct(acc, .keep_all = TRUE)

write_csv(filings, "output/filings_metadata.csv")

# ---- 3. Corpus ---------------------------------------------------------------
# Carpeta con los .txt descargados (ajustar si cambia la ruta)
dir_20f <- "C:/Users/mgomez/Downloads/edgar_Filings"

extraer_acc <- function(x) {
  str_remove_all(str_extract(x, "\\d{10}-?\\d{2}-?\\d{6}"), "-")
}

archivos <- list.files(dir_20f, pattern = "\\.txt$", recursive = TRUE,
                       full.names = TRUE, ignore.case = TRUE)
message("Archivos encontrados: ", length(archivos))
stopifnot(length(archivos) > 0)   # si falla acá, la ruta de dir_20f está mal

corpus <- tibble(file = archivos) |>
  mutate(base     = basename(file),
         acc      = extraer_acc(base),
         cik_file = as.integer(str_extract(base, "^\\d+"))) |>
  # metadatos de filings si hay coincidencia (no es obligatorio)
  left_join(filings |> select(acc, cik, date_filed), by = "acc") |>
  mutate(
    cik        = coalesce(cik, cik_file),
    # el accession trae el año de presentación en los dígitos 11-12
    anio_pres  = coalesce(year(date_filed),
                          2000L + as.integer(substr(acc, 11, 12))),
    date_filed = coalesce(date_filed, as.Date(paste0(anio_pres, "-01-01")))
  )

print(head(corpus |> select(base, acc, cik, anio_pres)))
message("CIK en archivos que NO están en empresas: ",
        paste(setdiff(unique(corpus$cik), empresas$cik), collapse = ", "))

corpus <- corpus |>
  inner_join(empresas |> select(cik, ticker, empresa, sector), by = "cik") |>
  mutate(anio_fiscal = anio_pres - 1) |>
  arrange(ticker, date_filed) |>
  distinct(ticker, anio_fiscal, .keep_all = TRUE) |>
  mutate(doc_id = paste(ticker, anio_fiscal, sep = "_"))

message("Documentos en el corpus: ", nrow(corpus))

# Extrae solo el documento principal (<TYPE>20-F), sin anexos, y limpia HTML.
# Importante: los 20-F recientes son Inline XBRL; hay que sacar los bloques
# ocultos (ix:header / ix:hidden) o aparecen etiquetas tipo "...member".
extraer_texto <- function(path) {
  raw <- read_file(path)
  ini <- str_locate(raw, fixed("<TYPE>20-F"))[1]
  if (!is.na(ini)) {
    resto <- substr(raw, ini, nchar(raw))
    fin   <- str_locate(resto, fixed("</DOCUMENT>"))[1]
    raw   <- if (is.na(fin)) resto else substr(resto, 1, fin)
  }
  raw |>
    # 1) bloque oculto de iXBRL (contextos, dimensiones, members)
    str_replace_all("(?is)<ix:header>.*?</ix:header>", " ") |>
    str_replace_all("(?is)<ix:hidden>.*?</ix:hidden>", " ") |>
    # 2) CSS / JS
    str_replace_all("(?is)<(script|style)[^>]*>.*?</\\1>", " ") |>
    # 3) elementos de bloque -> espacio, para no pegar palabras
    str_replace_all("(?i)</?(p|div|br|tr|td|th|li|h\\d)[^>]*>", " ") |>
    # 4) resto de etiquetas
    str_replace_all("<[^>]+>", " ") |>
    str_replace_all("&nbsp;|&#160;|&#xa0;|&#8203;", " ") |>
    str_replace_all("&amp;", "&") |>
    str_replace_all("&#?\\w+;", " ") |>
    str_replace_all("\\s+", " ") |>
    str_to_lower()
}

# ---- 4. Incidencia de palabras clave -----------------------------------------
# Regex explícitas (singular/plural y variantes), con límites de palabra.
# Antes se pegaba "s?" al final del término, lo que fallaba con términos de dos
# palabras: "exchange controlss?" no capturaba "exchange control" (singular).
patrones <- c(
  "inflation"         = "\\binflation(ary)?\\b",
  "devaluation"       = "\\bdevaluations?\\b",
  "exchange controls" = "\\bexchange controls?\\b",
  "default"           = "\\bdefaults?\\b",
  "restructuring"     = "\\brestructurings?\\b",
  "imf"               = "\\bimf\\b",
  "capital controls"  = "\\bcapital controls?\\b",
  "price controls"    = "\\bprice controls?\\b",
  "country risk"      = "\\bcountry risk\\b",
  "embi"              = "\\bembi\\b"
)
terminos <- names(patrones)

# Una sola pasada por documento: conteo de términos + conteo de palabras
procesar <- function(path) {
  txt <- extraer_texto(path)
  palabras <- tibble(text = txt) |>
    unnest_tokens(word, text) |>
    filter(str_detect(word, "^[a-z]+$")) |>
    count(word)
  tm <- map_int(patrones, ~ str_count(txt, .x))
  list(words = palabras,
       terms = tibble(term = names(tm), n = as.integer(tm)),
       n_words = sum(palabras$n))
}

resultados <- map(corpus$file, function(f) {
  message("Procesando: ", basename(f))
  procesar(f)
}) |> set_names(corpus$doc_id)

docs <- corpus |>
  mutate(n_words = map_int(resultados, "n_words")) |>
  select(doc_id, ticker, empresa, sector, anio_fiscal, n_words)

# Frecuencia de términos (por 10.000 palabras, para comparar entre documentos)
term_df <- imap_dfr(resultados, ~ mutate(.x$terms, doc_id = .y)) |>
  left_join(docs, by = "doc_id") |>
  mutate(per10k = n / n_words * 1e4,
         term = factor(term, levels = terminos))

write_csv(term_df, "output/incidencia_terminos.csv")

term_resumen <- term_df |>
  group_by(ticker, term) |>
  summarise(per10k = mean(per10k), total = sum(n), .groups = "drop")

p_heat <- ggplot(term_resumen, aes(term, ticker, fill = per10k)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(per10k, 1)), size = 3) +
  scale_fill_viridis_c(option = "C", direction = -1) +
  labs(title = "Incidencia de términos macro en los 20-F",
       subtitle = "Menciones por 10.000 palabras (promedio de todos los años)",
       x = NULL, y = NULL, fill = "x 10k") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
ggsave("output/heatmap_terminos.png", p_heat, width = 9, height = 6, dpi = 200)

p_time <- term_df |>
  ggplot(aes(anio_fiscal, per10k, color = ticker)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ term, scales = "free_y", ncol = 5) +
  labs(title = "Evolución de términos clave por empresa",
       x = "Año fiscal", y = "Menciones por 10.000 palabras") +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("output/terminos_en_el_tiempo.png", p_time, width = 14, height = 7, dpi = 200)

# ---- 5. Palabras distintivas por empresa (tf-idf) ----------------------------
word_counts <- imap_dfr(resultados, ~ mutate(.x$words, doc_id = .y)) |>
  left_join(docs |> select(doc_id, ticker, anio_fiscal), by = "doc_id")

# 5a. Listas de exclusión ------------------------------------------------------
# Nombres de las empresas y tickers (para no "distinguir" por el nombre)
stop_nombres <- empresas$empresa |> str_to_lower() |>
  str_split("[^a-z]+") |> unlist() |> unique()
stop_nombres <- c(stop_nombres, str_to_lower(empresas$ticker))

# Restos de formato, español suelto y nombres propios detectados en el gráfico
stop_extra <- c(
  # formato de página / encabezados
  "cont", "continued", "continuation", "format", "anonima",
  # español suelto
  "espacio", "representaciones", "entre", "consolidar", "financiera",
  "tarjeta", "cordial",
  # personas y lugares
  "julio", "patricio", "pepe", "brito", "carballo", "elsztain", "roca",
  "vaca", "muerta", "palo", "bajada", "lomas"
)

# Stopwords en español (por si algún 20-F trae texto en ese idioma)
stop_es <- stopwords::stopwords("es")

# Vocabulario inglés: deja afuera nombres propios, siglas y palabras en español
ingles <- tolower(qdapDictionaries::GradyAugmented)

# Términos técnicos relevantes que el diccionario puede no incluir
# (se conservan aunque no estén en `ingles`)
whitelist <- c("upstream", "downstream", "midstream", "repo", "arpu", "enre")

# 5b. tf-idf --------------------------------------------------------------------
# Cada empresa = un "documento" (se suman todos sus años).
# Primero se limpia el vocabulario y se calcula tf-idf; recién después se aplican
# los umbrales de frecuencia, para que el idf no quede inflado por palabras
# que existen en otras empresas pero se descartaron por tener pocas menciones.
tfidf <- word_counts |>
  group_by(ticker, word) |>
  summarise(n = sum(n), n_docs = n_distinct(anio_fiscal), .groups = "drop") |>
  anti_join(stop_words, by = "word") |>
  filter(nchar(word) > 3, nchar(word) <= 18,
         !str_detect(word, "(member|axis|domain|abstract|textblock)$"),
         !word %in% c(stop_nombres, stop_extra, stop_es),
         word %in% c(ingles, whitelist)) |>
  bind_tf_idf(word, ticker, n) |>
  filter(n >= 20, n_docs >= 3) |>      # aparece seguido y en varios años
  arrange(ticker, desc(tf_idf))

# Chequeos de calidad (deberían dar 0 filas / 0)
stopifnot(nrow(filter(tfidf, str_detect(word, "member|axis"))) == 0)
tfidf |> filter(nchar(word) > 15) |> print(n = 20)   # revisar a ojo

write_csv(tfidf, "output/tfidf_por_empresa.csv")

top_tfidf <- tfidf |> group_by(ticker) |>
  slice_max(tf_idf, n = 10, with_ties = FALSE) |>
  ungroup()
print(top_tfidf, n = Inf)

p_tfidf <- top_tfidf |>
  mutate(word = reorder_within(word, tf_idf, ticker)) |>
  ggplot(aes(tf_idf, word, fill = ticker)) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3),
                     expand = expansion(mult = c(0, 0.05))) +
  facet_wrap(~ ticker, scales = "free", ncol = 3) +
  labs(title = "Palabras distintivas por empresa (tf-idf)",
       x = "tf-idf", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(axis.text.y   = element_text(size = 8),
        strip.text    = element_text(face = "bold"),
        panel.spacing = unit(1.2, "lines"))
ggsave("output/tfidf_por_empresa.png", p_tfidf, width = 12, height = 14, dpi = 200)

# ---- 6. Análisis de sentimiento: Loughran-McDonald ---------------------------
# El diccionario LM se lee desde un CSV local (Notre Dame SRAF:
# https://sraf.nd.edu/loughranmcdonald-master-dictionary/).
# Se busca automáticamente en el directorio de trabajo; si hay más de uno,
# se usa el primero. En el CSV, cada categoría trae 0 (no pertenece) o el año
# en que la palabra fue incorporada (por eso se filtra flag != 0).
lm_file <- list.files(pattern = "Loughran.*MasterDictionary.*\\.csv$",
                      ignore.case = TRUE, full.names = TRUE)
if (!length(lm_file)) {
  stop("No encuentro el diccionario Loughran-McDonald (.csv) en: ", getwd(),
       "\nDescargalo de https://sraf.nd.edu/loughranmcdonald-master-dictionary/")
}
message("Diccionario LM: ", lm_file[1])

lm_raw <- read_csv(lm_file[1], show_col_types = FALSE) |>
  rename_with(str_to_title)          # robusto a mayúsculas/minúsculas

cats <- c("Negative", "Positive", "Uncertainty", "Litigious", "Constraining")
stopifnot(all(cats %in% names(lm_raw)))

lm <- lm_raw |>
  select(Word, all_of(cats)) |>
  pivot_longer(-Word, names_to = "sentiment", values_to = "flag") |>
  filter(flag != 0) |>
  transmute(word = str_to_lower(Word),
            sentiment = str_to_lower(sentiment))

print(count(lm, sentiment))

cats_principales <- str_to_lower(cats)

# 6.0 Conteo por documento (word_counts incluye TODAS las palabras, también las
# stopwords; para sentimiento no se filtran, igual que en la metodología LM).
sent_docs <- word_counts |>
  inner_join(lm, by = "word", relationship = "many-to-many") |>
  group_by(doc_id, ticker, anio_fiscal, sentiment) |>
  summarise(n = sum(n), .groups = "drop") |>
  left_join(docs |> select(doc_id, n_words), by = "doc_id") |>
  mutate(per1k = n / n_words * 1e3)

write_csv(sent_docs, "output/sentimiento_lm.csv")

# 6a. Sentimiento por empresa (palabras por 1.000, promedio de todos los años)
sent_empresa <- sent_docs |>
  filter(sentiment %in% cats_principales) |>
  group_by(ticker, sentiment) |>
  summarise(per1k = mean(per1k), .groups = "drop")

p_sent <- ggplot(sent_empresa, aes(per1k, reorder_within(ticker, per1k, sentiment))) +
  geom_col(aes(fill = sentiment), show.legend = FALSE) +
  scale_y_reordered() +
  facet_wrap(~ sentiment, scales = "free", nrow = 1) +
  labs(title = "Sentimiento Loughran-McDonald en los 20-F",
       subtitle = "Palabras por 1.000 (promedio de todos los años)",
       x = NULL, y = NULL) +
  theme_minimal()
ggsave("output/sentimiento_por_empresa.png", p_sent, width = 14, height = 5, dpi = 200)

# 6b. Categoría dominante por empresa
# Comparar per1k entre categorías no sirve (negative siempre es más grande que
# litigious, etc.). Se usa un índice RELATIVO: cuánto se desvía cada empresa del
# promedio del grupo en esa categoría (1 = promedio; 1,3 = 30% por encima).
sent_rel <- sent_empresa |>
  group_by(sentiment) |>
  mutate(indice = per1k / mean(per1k)) |>
  ungroup()

dominante <- sent_rel |>
  group_by(ticker) |>
  slice_max(indice, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(desc(indice))
print(dominante)
write_csv(sent_rel, "output/sentimiento_relativo.csv")

p_rel <- ggplot(sent_rel, aes(sentiment, ticker, fill = indice)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(indice, 2)), size = 3) +
  scale_fill_gradient2(low = "#2c7bb6", mid = "white", high = "#d7191c",
                       midpoint = 1, name = "Índice\n(1 = promedio)") +
  labs(title = "Perfil de sentimiento relativo por empresa",
       subtitle = "Rojo = más palabras de esa categoría que el promedio del grupo",
       x = NULL, y = NULL) +
  theme_minimal()
ggsave("output/sentimiento_relativo.png", p_rel, width = 8, height = 6, dpi = 200)

# 6c. Índice de tono neto: (pos - neg) / (pos + neg)
tono <- sent_docs |>
  filter(sentiment %in% c("positive", "negative")) |>
  select(doc_id, ticker, anio_fiscal, sentiment, n) |>
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) |>
  mutate(tono_neto = if_else(positive + negative == 0, NA_real_,
                             (positive - negative) / (positive + negative)))

write_csv(tono, "output/tono_neto.csv")

p_tono <- ggplot(tono, aes(anio_fiscal, tono_neto, color = ticker)) +
  geom_line() + geom_point(size = 1) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Tono neto de los 20-F (positivo - negativo)",
       subtitle = "Valores negativos = predominan las palabras negativas",
       x = "Año fiscal", y = "Índice de tono neto") +
  theme_minimal()
ggsave("output/tono_neto.png", p_tono, width = 10, height = 5, dpi = 200)

# 6d. Evolución en el tiempo de las categorías principales
p_sent_t <- sent_docs |>
  filter(sentiment %in% cats_principales) |>
  ggplot(aes(anio_fiscal, per1k, color = ticker)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ sentiment, scales = "free_y", nrow = 1) +
  labs(title = "Evolución del sentimiento LM por empresa",
       x = "Año fiscal", y = "Palabras por 1.000") +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("output/sentimiento_en_el_tiempo.png", p_sent_t, width = 15, height = 5, dpi = 200)

# 6e. Palabras que más pesan en cada categoría
top_palabras_sent <- word_counts |>
  inner_join(lm, by = "word", relationship = "many-to-many") |>
  filter(sentiment %in% cats_principales) |>
  group_by(sentiment, word) |>
  summarise(n = sum(n), .groups = "drop") |>
  group_by(sentiment) |>
  slice_max(n, n = 15, with_ties = FALSE) |>
  ungroup()

print(top_palabras_sent, n = Inf)

p_palabras <- top_palabras_sent |>
  mutate(word = reorder_within(word, n, sentiment)) |>
  ggplot(aes(n, word, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  scale_x_continuous(labels = label_comma()) +
  facet_wrap(~ sentiment, scales = "free", nrow = 1) +
  labs(title = "Palabras LM más frecuentes por categoría", x = "Frecuencia", y = NULL) +
  theme_minimal()
ggsave("output/palabras_sentimiento.png", p_palabras, width = 14, height = 5, dpi = 200)

# 6f. Chequeo de robustez: tono neto sin términos contables/técnicos
# En 20-F (sobre todo bancos) palabras como "loss", "impairment" o "default"
# son vocabulario contable estándar y no necesariamente tono negativo.
# Además, "default", "restructuring" y "devaluation" ya se analizan en la
# sección 4, así que acá se excluyen para no contarlas dos veces.
neg_tecnicas <- c("loss", "losses", "impairment", "impairments", "depreciation",
                  "default", "defaults", "defaulted", "restructuring",
                  "restructured", "devaluation", "devaluations",
                  "claim", "claims")

tono_aj <- word_counts |>
  inner_join(lm |> filter(sentiment %in% c("positive", "negative")),
             by = "word", relationship = "many-to-many") |>
  filter(!(sentiment == "negative" & word %in% neg_tecnicas)) |>
  group_by(doc_id, ticker, anio_fiscal, sentiment) |>
  summarise(n = sum(n), .groups = "drop") |>
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) |>
  mutate(tono_neto_aj = if_else(positive + negative == 0, NA_real_,
                                (positive - negative) / (positive + negative)))

write_csv(tono_aj, "output/tono_neto_ajustado.csv")

comp_tono <- tono |> select(doc_id, ticker, anio_fiscal, tono_neto) |>
  left_join(tono_aj |> select(doc_id, tono_neto_aj), by = "doc_id") |>
  pivot_longer(c(tono_neto, tono_neto_aj), names_to = "version", values_to = "valor") |>
  mutate(version = recode(version, tono_neto = "Original",
                          tono_neto_aj = "Sin términos contables"))

p_comp <- comp_tono |>
  group_by(ticker, version) |>
  summarise(valor = mean(valor, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(valor, reorder(ticker, valor), fill = version)) +
  geom_col(position = "dodge") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Tono neto: original vs. ajustado",
       subtitle = "Si el ranking casi no cambia, el resultado es robusto",
       x = "Tono neto promedio", y = NULL, fill = NULL) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("output/tono_neto_robustez.png", p_comp, width = 9, height = 6, dpi = 200)

message("Listo. Resultados en ./output")
