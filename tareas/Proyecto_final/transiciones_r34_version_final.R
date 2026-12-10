# =========================================================
# MOVILIDAD LABORAL SECTORIAL (r34) - MLER
# Convertibilidad (1997-1999) vs post convertibilidad (2003-2005)
#
# Todo lo que se muestra en la presentacion sale de este script:
#  1) Tabla por trabajador x relacion: inicio, fin, duracion, salida maxima previa, gap
#  2) Transicion directa limpia (gap = 1, desempate por duracion de la relacion de
#     ORIGEN) y, como chequeo de robustez, punta a punta
#  3) Redes ponderadas por cantidad de trabajadores (SIN usar 'pondera'):
#     conteos, normalizada global y normalizada por origen
#  4) Balance neto (expulsores / absorbedores) con test binomial + correccion BH
#  5) Metricas de red con igraph: nodos, enlaces posibles vs efectivos, densidad,
#     reciprocidad, grados, fuerza, PageRank, intermediacion
#  6) Movilidad intrasectorial vs intersectorial y retencion por sector
#  7) Heatmaps de cada red con LOS MISMOS sectores y el MISMO orden de cluster
#  8) Matriz de diferencias (v2 - v1) y heatmap de diferencias, mismos sectores/orden
#  9) Grafos de ambas redes (igraph), con diseno comun
#
# Cuando usar cada matriz:
#   conteos -> volumen (balance neto, grado, centralidad, grafos, heatmap de cada red)
#   global  -> comparar ventanas (diferencias, % dentro/entre sectores)
#   origen  -> hacia donde van los que salen de cada sector (no se muestra en la presentacion)
#
# Datos (panel mensual): id_trabajador, id_relacion, tiempo (AAAAMM), r34, ...
# OJO: id_relacion NO es cronologico; las fechas se derivan de 'tiempo'.
# Requiere: data.table, igraph, heatmaply, ggplot2, htmlwidgets
# =========================================================
suppressPackageStartupMessages({
  library(data.table)
  library(igraph)
  library(heatmaply)
  library(ggplot2)
  library(htmlwidgets)
})

# ---------------- CONFIG ----------------
ventanas <- list(
  v1 = list(archivo = "mler_ventana1.csv", ini = 199701, fin = 199912),
  v2 = list(archivo = "mler_ventana2.csv", ini = 200301, fin = 200512)
)
criterios <- c("gap1","gap01", "punta")   # tablas para ambos; "punta" queda como chequeo de robustez
GRAFICOS_CRITERIOS <- "gap1"      # criterios para los que se dibujan heatmaps, grafos y barras
GAP       <- 1       # gap = inicio de la relacion - SALIDA MAXIMA de las relaciones previas (meses)
                     # gap 1 = entra el mes siguiente a la ultima salida (transicion directa)
DESEMPATE <- "origen"      # varias transiciones con gap 1: gana la de mayor duracion de
                           # la relacion de "origen" | "destino" | "suma"
EXCLUIR_R34_CERO <- TRUE   # r34 == 0 ("Sin definir"): la relacion SI cuenta para detectar
                           # solapamientos, pero se descartan transiciones con origen o destino 0
MIN_VOL   <- 30      # volumen minimo (entradas+salidas) para CLASIFICAR un sector
MIN_VOL_HEATMAP <- 30   # heatmaps: sectores con al menos este volumen en ALGUNA ventana
                        # (mismos sectores y orden en las dos redes); 1 = todos los que se mueven
K_CLUST   <- 8       # clusters marcados en los heatmaps
ALFA      <- 0.05    # umbral del test binomial (corregido por BH)
TOP_N     <- 15      # sectores por lado en el grafico de balance
TOP_TABLA <- 5       # sectores por lado en la tabla de expulsores / absorbedores
TH_GRAFO  <- 8       # grafos: solo enlaces con al menos este numero de trabajadores
MIN_SAL_RETENCION <- 30    # tabla de retencion por sector: minimo de salidas
MIN_SAL_GRANDES   <- 300   # "mas cerrados / mas abiertos": minimo de salidas en AMBAS ventanas
MIN_SAL_ORIGEN_DIF <- 10   # diferencia por origen: NA si el origen tiene menos salidas
archivo_dic <- "diccionario_r34.csv"   # hoja DESC_R34 exportada (columnas: r34, descripcion)
out_dir   <- "salida_transiciones"
dir.create(out_dir, showWarnings = FALSE)
# ----------------------------------------

ventanas <- Filter(function(v) {
  ok <- file.exists(v$archivo)
  if (!ok) message("No se encontro ", v$archivo, ": se omite esa ventana.")
  ok
}, ventanas)

a_idx <- function(x) (x %/% 100) * 12 + (x %% 100)   # AAAAMM -> indice mensual

# ---------------------------------------------------------
# 1) TABLA POR TRABAJADOR x RELACION (id_trabajador, id_relacion)
#    inicio, fin, duracion en meses, salida maxima previa y gap
# ---------------------------------------------------------
# Para cada trabajador las relaciones se ordenan por inicio (y fin). La
# "salida maxima previa" de una relacion es el mayor mes de fin entre TODAS las
# relaciones anteriores (asi un empleo que sigue vigente tapa la salida de otro).
#   gap = inicio - salida_maxima_previa
#   gap <= 0 : solapamiento (todavia tenia otro empleo)    gap = 1 : transicion directa
tabla_relaciones <- function(archivo, ini, fin) {
  dt <- fread(archivo, select = c("id_trabajador", "id_relacion", "tiempo", "r34"))
  dt <- dt[tiempo >= ini & tiempo <= fin & !is.na(r34)]
  dt[, m := a_idx(tiempo)]
  # r34 es constante dentro de cada relacion (verificado en los datos)
  rel <- dt[, .(r34 = as.character(first(r34)),
                a = min(m), b = max(m),          # primer y ultimo mes observado
                meses_datos = .N),               # meses con datos
            by = .(id_trabajador, id_relacion)]
  rel[, dur := b - a + 1]                         # duracion en meses (calendario)
  setorder(rel, id_trabajador, a, b, id_relacion)
  rel[, orden := seq_len(.N), by = id_trabajador]
  rel[, sal_max_prev := shift(cummax(b), 1L), by = id_trabajador]
  rel[, gap := a - sal_max_prev]
  rel
}

aaaamm <- function(m) ifelse(is.na(m), NA_integer_, as.integer(((m - 1) %/% 12) * 100 + ((m - 1) %% 12) + 1))

exportar_relaciones <- function(rel, nombre) {
  fwrite(rel[, .(id_trabajador, id_relacion, r34,
                 inicio = aaaamm(a), fin = aaaamm(b),
                 meses_duracion = dur, meses_con_datos = meses_datos,
                 salida_max_previa = aaaamm(sal_max_prev), gap)],
         file.path(out_dir, paste0("relaciones_", nombre, ".csv")))
}

# ---------------------------------------------------------
# 2) CRITERIOS DE TRANSICION (una sola por trabajador)
# ---------------------------------------------------------
quitar_cero <- function(x) if (EXCLUIR_R34_CERO) x[origen != "0" & destino != "0"] else x

# A) Punta a punta: relacion con el primer inicio -> relacion con la ultima salida
#    (empates: la de mayor duracion). Si es la misma relacion, no hay transicion.
trans_punta <- function(rel) {
  r <- copy(rel)
  setorder(r, id_trabajador, a, -dur)
  pri <- unique(r, by = "id_trabajador")
  setorder(r, id_trabajador, -b, -dur)
  ult <- unique(r, by = "id_trabajador")
  x <- merge(pri[, .(id_trabajador, id_o = id_relacion, origen = r34)],
             ult[, .(id_trabajador, id_d = id_relacion, destino = r34, gap)],
             by = "id_trabajador")
  quitar_cero(x[id_o != id_d, .(id_trabajador, id_o, id_d, origen, destino, gap)])
}

# B) Transicion directa limpia: gap == GAP respecto de la SALIDA MAXIMA previa.
#    Origen = relacion previa cuya salida es esa salida maxima (empate: la mas larga).
#    Si el trabajador tiene varias transiciones con gap == GAP, se queda con la de
#    mayor duracion segun DESEMPATE.
trans_gap <- function(rel, gap_obj = GAP, desempate = DESEMPATE) {
  cand <- rel[gap == gap_obj,
              .(id_trabajador, id_d = id_relacion, destino = r34, dur_d = dur,
                orden_d = orden, sal_prev = sal_max_prev)]
  prev <- rel[, .(id_trabajador, id_o = id_relacion, origen = r34, b_o = b,
                  dur_o = dur, orden_o = orden)]
  x <- merge(cand, prev, by = "id_trabajador", allow.cartesian = TRUE)
  x <- x[orden_o < orden_d & b_o == sal_prev]
  setorder(x, id_trabajador, id_d, -dur_o)
  x <- unique(x, by = c("id_trabajador", "id_d"))            # un origen por transicion
  x[, clave := switch(desempate, origen = dur_o, destino = dur_d, suma = dur_o + dur_d)]
  setorder(x, id_trabajador, -clave, -dur_d, orden_d)
  x <- unique(x, by = "id_trabajador")                       # una transicion por trabajador
  quitar_cero(x[, .(id_trabajador, id_o, id_d, origen, destino, dur_o, dur_d)])
}

# ---------------------------------------------------------
# 3) DIAGNOSTICO DESCRIPTIVO para elegir criterio
# ---------------------------------------------------------
cat_gap <- function(g) cut(g, c(-Inf, 0, 1, 2, 3, 6, 12, Inf),
                           labels = c("<=0 (solapa)", "1", "2", "3", "4-6", "7-12", ">12"))

diagnostico <- function(rel, nombre) {
  cat("\n==========", nombre, "==========\n")
  n2 <- rel[, .N, by = id_trabajador][N >= 2, .N]
  cat("Trabajadores:", uniqueN(rel$id_trabajador), "| relaciones:", nrow(rel),
      "| trabajadores con >=2 relaciones:", n2, "\n")
  cat("\nGap por relacion (relaciones que no son la primera del trabajador):\n")
  print(table(cat_gap(rel$gap[!is.na(rel$gap)])))

  tg <- trans_gap(rel); tp <- trans_punta(rel)
  # empates: trabajadores con mas de una transicion con gap == GAP
  nc <- rel[gap == GAP, .N, by = id_trabajador]
  cat("\nGAP =", GAP, ": trabajadores con transicion:", nrow(tg),
      sprintf("(%.1f%% de los de >=2 relaciones)", 100 * nrow(tg) / n2),
      "| con mas de un candidato (empate):", nc[N > 1, .N], "\n")
  for (k in setdiff(c("origen", "destino", "suma"), DESEMPATE)) {
    tk <- trans_gap(rel, GAP, k)
    m <- merge(tg, tk, by = "id_trabajador", suffixes = c("", "_k"))
    cat("  la transicion elegida cambia con desempate =", k, ":",
        m[id_o != id_o_k | id_d != id_d_k, .N], "trabajadores\n")
  }
  cat("  mismo sector:", round(100 * tg[, mean(origen == destino)], 1), "%\n")

  cat("\nPUNTA A PUNTA: trabajadores:", nrow(tp),
      sprintf("(%.1f%%)", 100 * nrow(tp) / n2),
      "| mismo sector:", round(100 * tp[, mean(origen == destino)], 1), "%\n")
  cat("  gap de la relacion destino en punta a punta (% de trabajadores):\n")
  print(round(100 * prop.table(table(cut(tp$gap, c(-Inf, 0, 1, 3, 12, Inf),
        labels = c("<=0 (simultaneo)", "1 (directa)", "2-3", "4-12", ">12")))), 1))
  m <- merge(tg, tp, by = "id_trabajador", suffixes = c("_g", "_p"))
  cat("\nCoincidencia gap1 vs punta: en ambos =", nrow(m),
      "| mismo par de sectores =", m[origen_g == origen_p & destino_g == destino_p, .N],
      "| mismas relaciones =", m[id_o_g == id_o_p & id_d_g == id_d_p, .N], "\n")

  res <- data.table(criterio = c("gap = 1 (directa limpia)", "punta a punta"),
                    trabajadores = c(nrow(tg), nrow(tp)),
                    pct_de_multirrelacion = round(100 * c(nrow(tg), nrow(tp)) / n2, 1),
                    pct_mismo_sector = round(100 * c(tg[, mean(origen == destino)],
                                                     tp[, mean(origen == destino)]), 1))
  fwrite(res, file.path(out_dir, paste0("diag_cobertura_", nombre, ".csv")))

  g <- ggplot(data.table(cat = cat_gap(rel$gap[!is.na(rel$gap)]))[, .N, by = cat],
              aes(cat, N)) + geom_col(fill = "#264653") +
    labs(title = paste("Gap respecto de la salida maxima previa -", nombre),
         x = "Gap (meses)", y = "Relaciones") + theme_minimal(base_size = 11)
  ggsave(file.path(out_dir, paste0("diag_gap_", nombre, ".png")), g,
         width = 8, height = 4.5, dpi = 200)
  invisible(res)
}

rels <- lapply(ventanas, function(v) tabla_relaciones(v$archivo, v$ini, v$fin))
for (n in names(rels)) { exportar_relaciones(rels[[n]], n); diagnostico(rels[[n]], n) }

#lapply(rels, function(r) r[!is.na(gap), .(gap0 = sum(gap == 0), solapa = sum(gap < 0))])

# ---------------------------------------------------------
# 4) NODOS Y MATRICES: TODOS los sectores r34 observados en alguna ventana
#    (se conservan aunque no tengan transiciones)
# ---------------------------------------------------------
sectores <- sort(unique(as.integer(unlist(lapply(rels, function(r) r$r34)))))
if (EXCLUIR_R34_CERO) sectores <- sectores[sectores != 0]
sectores <- as.character(sectores)
cat("\nSectores r34 (nodos, comunes a ambas ventanas):", length(sectores), "\n")

# Diccionario de sectores (opcional: si no esta el archivo, se usan solo los codigos)
dic <- if (file.exists(archivo_dic)) {
  fread(archivo_dic, encoding = "UTF-8")[, .(sector = as.character(r34), descripcion)]
} else data.table(sector = character(), descripcion = character())
nombre   <- function(s) dic$descripcion[match(as.character(s), dic$sector)]
etiqueta <- function(s, n = 45) {            # "7500 Agencias de empleo eventual"
  d <- nombre(s); d <- ifelse(is.na(d), "", substr(d, 1, n))
  trimws(paste(s, d))
}

matriz_ady <- function(t, sectores) {
  tab <- t[, .N, by = .(origen, destino)]
  M <- matrix(0, length(sectores), length(sectores),
              dimnames = list(sectores, sectores))
  M[cbind(match(tab$origen, sectores), match(tab$destino, sectores))] <- tab$N
  M
}

# Tres versiones de la matriz. Los totales incluyen la diagonal (cambios de
# empleo dentro del mismo sector), porque son transiciones observadas.
normalizar <- function(M) {
  tot <- sum(M)
  sal <- rowSums(M)
  list(
    conteos = M,
    global  = if (tot > 0) M / tot else M,        # cada celda / total de la ventana
    origen  = M / ifelse(sal > 0, sal, 1)         # cada fila / sus salidas; filas sin salidas = 0
  )
}

# Red ponderada por CONTEOS; las versiones normalizadas quedan como atributos del enlace
construir_grafo <- function(nm) {
  g  <- graph_from_adjacency_matrix(nm$conteos, mode = "directed",
                                    weighted = TRUE, diag = TRUE)
  el <- as_edgelist(g, names = TRUE)
  E(g)$p_global <- nm$global[el]
  E(g)$p_origen <- nm$origen[el]
  g
}

# ---------------------------------------------------------
# 5) BALANCE NETO sobre CONTEOS ABSOLUTOS (igraph, sin bucles)
#    Balance_i = Entradas_i - Salidas_i
#    Test binomial: bajo H0 (sector equilibrado) cada movimiento es una entrada con p = 0,5.
#    Se corrige por la cantidad de sectores evaluados (Benjamini-Hochberg).
# ---------------------------------------------------------
balance_igraph <- function(M_conteos) {
  g <- graph_from_adjacency_matrix(M_conteos, mode = "directed",
                                   weighted = TRUE, diag = FALSE)
  b <- data.table(sector   = V(g)$name,
                  salidas  = strength(g, mode = "out", weights = E(g)$weight),
                  entradas = strength(g, mode = "in",  weights = E(g)$weight))
  b[, `:=`(neto = entradas - salidas, vol = entradas + salidas)]
  b[, neto_rel := fifelse(vol > 0, neto / vol, NA_real_)]
  pb <- function(e, v) if (v > 0) binom.test(e, v, 0.5)$p.value else NA_real_
  b[, p := mapply(pb, entradas, vol)]
  b[, p_adj := p.adjust(p, "BH")]
  b[, rol := fcase(vol < MIN_VOL,             "Bajo volumen (no concluyente)",
                   p_adj < ALFA & neto > 0,   "Absorbedor neto",
                   p_adj < ALFA & neto < 0,   "Expulsor neto",
                   default =                  "Equilibrado (sin evidencia)")]
  b[, descripcion := nombre(sector)]
  setcolorder(b, c("sector", "descripcion"))
  b[order(-neto)]          # se conservan TODOS los sectores, incluso los sin movimientos
}

pal_rol <- c("Absorbedor neto" = "#2a9d8f", "Expulsor neto" = "#e76f51",
             "Equilibrado (sin evidencia)" = "grey70",
             "Bajo volumen (no concluyente)" = "grey90")

# ---------------------------------------------------------
# 6) METRICAS DE RED con igraph (sin bucles)
#    - Nodos / enlaces posibles vs efectivos / densidad / reciprocidad
#    - Grado de entrada y salida: con cuantos sectores DISTINTOS intercambia trabajadores
#    - Fuerza: cuantos trabajadores entran y salen
#    - PageRank (ponderado) e intermediacion (distancia = 1 / peso, normalizada)
#    - Esparsidad: distribucion de trabajadores por enlace
# ---------------------------------------------------------
metricas_red <- function(M) {
  N <- nrow(M)
  L <- M; diag(L) <- 0
  g <- graph_from_adjacency_matrix(L, mode = "directed", weighted = TRUE, diag = FALSE)
  g <- delete_vertices(g, which(degree(g, mode = "all") == 0))   # sectores sin enlaces entre sectores
  nv <- vcount(g); ne <- ecount(g); w <- E(g)$weight

  cen <- data.table(
    sector         = V(g)$name,
    grado_in       = degree(g, mode = "in"),
    grado_out      = degree(g, mode = "out"),
    fuerza_in      = strength(g, mode = "in",  weights = w),
    fuerza_out     = strength(g, mode = "out", weights = w),
    pagerank       = page_rank(g, directed = TRUE, weights = w)$vector,
    intermediacion = betweenness(g, directed = TRUE, weights = 1 / w, normalized = TRUE)
  )
  cen[, descripcion := nombre(sector)]
  setcolorder(cen, c("sector", "descripcion"))
  cen <- cen[order(-(grado_in + grado_out))]

  resumen <- data.table(
    nodos_universo                   = N,
    nodos_con_movimiento_con_bucles  = sum((rowSums(M) + colSums(M)) > 0),
    nodos_con_grado_sin_bucles       = nv,
    enlaces_posibles_con_bucles      = N * N,
    enlaces_efectivos_con_bucles     = sum(M > 0),
    bucles                           = sum(diag(M) > 0),
    enlaces_posibles_sin_bucles      = N * (N - 1),
    enlaces_efectivos_sin_bucles     = ne,
    densidad_universo_con_bucles_pct = 100 * sum(M > 0) / (N * N),
    densidad_universo_sin_bucles_pct = 100 * ne / (N * (N - 1)),
    densidad_activos_sin_bucles_pct  = 100 * ne / (nv * (nv - 1)),
    reciprocidad_pct                 = 100 * reciprocity(g),
    grado_medio_entrada              = mean(cen$grado_in),
    grado_medio_salida               = mean(cen$grado_out),
    grado_max_entrada                = max(cen$grado_in),
    grado_max_salida                 = max(cen$grado_out),
    grado_mediano_total              = median(cen$grado_in + cen$grado_out),
    enlaces_1_trabajador_pct         = 100 * mean(w == 1),
    enlaces_3_o_menos_pct            = 100 * mean(w <= 3),
    enlaces_ge_umbral_grafo          = sum(w >= TH_GRAFO),
    peso_mediano                     = median(w),
    peso_medio                       = mean(w),
    trabajadores_en_enlaces_3_o_menos_pct = 100 * sum(w[w <= 3]) / sum(w),
    transiciones_total               = sum(M),
    transiciones_mismo_sector        = sum(diag(M)),
    mismo_sector_pct                 = 100 * sum(diag(M)) / sum(M)
  )
  list(resumen = resumen, centralidad = cen)
}

lider <- function(cen, col) cen$sector[which.max(cen[[col]])]

# ---------------------------------------------------------
# 7) INTRASECTORIAL vs INTERSECTORIAL y RETENCION por sector
#    retencion = salidas que quedan en el mismo sector / salidas totales del sector
#    (diagonal sobre el total de la fila de la matriz de CONTEOS)
# ---------------------------------------------------------
intra_inter <- function(M) {
  tot <- sum(M); intra <- sum(diag(M))
  data.table(total = tot, intra = intra, inter = tot - intra,
             pct_intra = 100 * intra / tot, pct_inter = 100 * (tot - intra) / tot)
}

retencion_sector <- function(M) {
  sal <- rowSums(M)
  data.table(sector = rownames(M), descripcion = nombre(rownames(M)),
             salidas = sal, intra = diag(M),
             retencion = fifelse(sal > 0, diag(M) / sal, NA_real_))
}

# ---------------------------------------------------------
# 8) HEATMAPS con los MISMOS sectores y el MISMO orden en las dos redes
#    - Sectores: volumen (entradas + salidas, sin bucles) >= MIN_VOL_HEATMAP en ALGUNA ventana.
#    - Orden y clusters: Ward sobre la SUMA de las dos redes (log1p), un solo orden para
#      Red 1, Red 2 y diferencias -> los tres mapas se pueden comparar a ojo.
#    - Sin diagonal (permanecer en el sector) y misma escala de color en las dos redes.
# ---------------------------------------------------------
orden_comun <- function(mats_conteos) {
  vols <- sapply(mats_conteos, function(M) { M0 <- M; diag(M0) <- 0; rowSums(M0) + colSums(M0) })
  keep <- rownames(vols)[apply(vols >= max(MIN_VOL_HEATMAP, 1), 1, any)]
  S <- Reduce(`+`, lapply(mats_conteos, function(M) { M0 <- M; diag(M0) <- 0; M0[keep, keep] }))
  hc <- hclust(dist(log1p(cbind(S, t(S)))), method = "ward.D2")
  list(ord = keep[hc$order],
       cl  = as.integer(cutree(hc, k = min(K_CLUST, length(keep)))[hc$order]))
}

lineas_cluster <- function(cl) head(cumsum(rle(cl)$lengths), -1)

heatmap_comun <- function(nm, bal, oc, titulo, base, dir_c, tipo = "conteos", vmax = NULL) {
  K  <- length(oc$ord)
  Z  <- nm[[tipo]]; diag(Z) <- 0
  Zo <- Z[oc$ord, oc$ord]
  Zp <- if (tipo == "conteos") log1p(Zo) else Zo
  clave <- if (tipo == "conteos") "log(1 + trab.)" else "prop. de salidas"
  lim <- c(0, if (is.null(vmax)) max(Zp) else vmax)

  side <- data.frame(
    Cluster = factor(oc$cl),
    Rol     = factor(bal$rol[match(oc$ord, bal$sector)]),
    row.names = oc$ord)

  cnt <- nm$conteos[oc$ord, oc$ord]
  txt <- if (tipo == "conteos") sprintf("%d trabajadores", as.integer(cnt))
         else sprintf("%d trabajadores (%.1f%% de las salidas del origen)", as.integer(cnt), 100 * as.vector(Zo))
  hov <- matrix(sprintf("Origen %s -> Destino %s: %s",
                        etiqueta(rep(oc$ord, times = K)), etiqueta(rep(oc$ord, each = K)), txt), K, K)

  p <- heatmaply(Zp, Rowv = FALSE, Colv = FALSE,
                 colors = hcl.colors(100, "YlOrRd", rev = TRUE), limits = lim,
                 row_side_colors = side, col_side_colors = side["Cluster"],
                 custom_hovertext = hov,
                 xlab = "Sector de destino (r34)", ylab = "Sector de origen (r34)",
                 main = titulo, key.title = clave,
                 fontsize_row = 5, fontsize_col = 5, grid_color = "grey92")
  saveWidget(p, file.path(dir_c, paste0(base, "_", tipo, ".html")), selfcontained = TRUE)

  d <- as.data.table(as.table(Zp)); setnames(d, c("origen", "destino", "v"))
  d[, origen  := factor(origen,  levels = rev(oc$ord))]
  d[, destino := factor(destino, levels = oc$ord)]
  c0 <- lineas_cluster(oc$cl)
  gg <- ggplot(d, aes(destino, origen, fill = v)) +
    geom_tile() +
    geom_vline(xintercept = c0 + 0.5, colour = "grey30", linewidth = 0.3) +
    geom_hline(yintercept = K - c0 + 0.5, colour = "grey30", linewidth = 0.3) +
    scale_fill_gradientn(colours = hcl.colors(100, "YlOrRd", rev = TRUE), limits = lim, name = clave) +
    labs(title = titulo, x = "Destino (r34)", y = "Origen (r34)") +
    theme_minimal(base_size = 9) +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 4),
          axis.text.y = element_text(size = 4), panel.grid = element_blank())
  ggsave(file.path(dir_c, paste0(base, "_", tipo, ".png")), gg, width = 11, height = 10, dpi = 200)
  invisible(p)
}

# ---------------------------------------------------------
# 9) GRAFOS de ambas redes (igraph)
#    - Solo enlaces con al menos TH_GRAFO trabajadores (con todos seria ilegible).
#    - Un diseno COMUN: Fruchterman-Reingold sobre la union de los enlaces de las dos redes;
#      los componentes chicos se ubican en circulo alrededor.
#    - Tamano del nodo = trabajadores que entran + salen; color = rol (balance neto);
#      se etiquetan los 10 sectores de mayor movimiento.
# ---------------------------------------------------------
dibujar_grafos <- function(norm, balances, dir_c, criterio) {
  Ts <- lapply(norm, function(nm) { L <- nm$conteos; diag(L) <- 0; L[L < TH_GRAFO] <- 0; L })
  U  <- Reduce(`+`, lapply(Ts, log1p))
  gu <- graph_from_adjacency_matrix(U, mode = "directed", weighted = TRUE, diag = FALSE)
  gu <- as_undirected(gu, mode = "collapse", edge.attr.comb = list(weight = "sum", "ignore"))
  gu <- delete_vertices(gu, which(degree(gu) == 0))

  comp    <- components(gu)
  nombres <- V(gu)$name
  lay     <- matrix(0, nrow = length(nombres), ncol = 2, dimnames = list(nombres, NULL))
  k_main  <- which.max(comp$csize)

  set.seed(11)
  sub <- induced_subgraph(gu, nombres[comp$membership == k_main])
  P   <- layout_with_fr(sub, weights = E(sub)$weight, niter = 1000)
  P   <- sweep(P, 2, colMeans(P)); P <- P / max(abs(P))
  r   <- sqrt(rowSums(P^2)); P <- P * ifelse(r > 0, r^0.5 / r, 1)   # abre el nucleo denso
  rownames(P) <- V(sub)$name
  lay[rownames(P), ] <- P

  otros <- setdiff(seq_len(comp$no), k_main)
  for (k in seq_along(otros)) {
    ang <- 2 * pi * (k - 0.5) / length(otros)
    ctr <- c(cos(ang), sin(ang)) * 1.2
    vv  <- nombres[comp$membership == otros[k]]
    if (length(vv) == 1) {
      Q <- matrix(0, 1, 2)
    } else {
      sg <- induced_subgraph(gu, vv)
      Q  <- layout_with_fr(sg); Q <- sweep(Q, 2, colMeans(Q)); Q <- Q / max(abs(Q), 1e-9)
      vv <- V(sg)$name
    }
    lay[vv, ] <- sweep(0.1 * Q, 2, ctr, "+")
  }

  maxw <- max(sapply(Ts, max))
  for (n in names(Ts)) {
    Tn <- Ts[[n]]; bal <- balances[[n]]; v <- ventanas[[n]]
    g  <- graph_from_adjacency_matrix(Tn, mode = "directed", weighted = TRUE, diag = FALSE)
    g  <- delete_vertices(g, which(degree(g) == 0))
    nv <- V(g)$name
    st  <- bal$vol[match(nv, bal$sector)]
    rol <- bal$rol[match(nv, bal$sector)]
    col <- fifelse(rol == "Expulsor neto", "#E76F51",
                   fifelse(rol == "Absorbedor neto", "#2A9D8F", "#9AA3AF"))
    top <- nv[order(-st)][seq_len(min(10, length(nv)))]

    png(file.path(dir_c, paste0("grafo_", n, ".png")), width = 1800, height = 1650, res = 200)
    par(mar = c(0.5, 0.5, 2.5, 0.5))
    plot(g, layout = lay[nv, , drop = FALSE],
         vertex.size = 2 + 0.45 * sqrt(st), vertex.color = col, vertex.frame.color = "white",
         vertex.label = ifelse(nv %in% top, nv, ""), vertex.label.color = "#1B2A41",
         vertex.label.font = 2, vertex.label.cex = 0.8,
         edge.width = 0.4 + 2.6 * sqrt(E(g)$weight / maxw),
         edge.arrow.size = 0.3, edge.color = adjustcolor("#4A5568", alpha.f = 0.35),
         edge.curved = 0.12,
         main = sprintf("Red %s (%s-%s, criterio %s): %d sectores, %d enlaces de %d o mas trabajadores",
                        sub("v", "", n), v$ini, v$fin, criterio, vcount(g), ecount(g), TH_GRAFO))
    legend("bottomleft", legend = c("Expulsor neto", "Absorbedor neto", "Sin diferencia clara"),
           pch = 21, pt.bg = c("#E76F51", "#2A9D8F", "#9AA3AF"), col = "white",
           pt.cex = 1.6, bty = "n")
    dev.off()
  }
  invisible(lay)
}

# ---------------------------------------------------------
# 10) PROCEDIMIENTO COMPLETO para un criterio (identico para ambas ventanas)
# ---------------------------------------------------------
analizar <- function(criterio) {
  cat("\n\n#################### CRITERIO:", criterio, "####################\n")
  dir_c <- file.path(out_dir, criterio); dir.create(dir_c, showWarnings = FALSE)
  graficos <- criterio %in% GRAFICOS_CRITERIOS

  trans  <- lapply(rels, function(rel)
    if (criterio == "gap1") trans_gap(rel) else trans_punta(rel))
  mats   <- lapply(trans, matriz_ady, sectores = sectores)
  norm   <- lapply(mats, normalizar)
  grafos <- lapply(norm, construir_grafo)

  for (n in names(mats)) {
    # chequeos de integridad: una transicion por trabajador y la matriz suma lo mismo
    stopifnot(!anyDuplicated(trans[[n]]$id_trabajador),
              sum(mats[[n]]) == nrow(trans[[n]]))
    for (k in names(norm[[n]]))
      fwrite(as.data.table(norm[[n]][[k]], keep.rownames = "origen"),
             file.path(dir_c, paste0("adyacencia_", k, "_", n, ".csv")))
    write_graph(grafos[[n]], file.path(dir_c, paste0("red_", n, ".graphml")), "graphml")
  }
  saveRDS(list(trans = trans, mats = norm, grafos = grafos), file.path(dir_c, "redes.rds"))

  # ---- Balance siempre sobre CONTEOS ABSOLUTOS ----
  balances <- lapply(norm, function(nm) balance_igraph(nm$conteos))

  for (n in names(balances)) {
    cat("\n--- Balance", n, "(", criterio, ") ---\n")
    print(balances[[n]][, .N, by = rol])
    cat("Top expulsores:\n");   print(head(balances[[n]][rol == "Expulsor neto"][order(neto)], 10))
    cat("Top absorbedores:\n"); print(head(balances[[n]][rol == "Absorbedor neto"][order(-neto)], 10))
    fwrite(balances[[n]], file.path(dir_c, paste0("balance_neto_", n, ".csv")))

    if (graficos) {
      b <- balances[[n]][vol > 0]
      b <- unique(rbind(head(b[order(neto)], TOP_N), head(b[order(-neto)], TOP_N)), by = "sector")
      b[, etq := etiqueta(sector)]
      b[, etq := factor(etq, levels = etq[order(neto)])]
      g <- ggplot(b, aes(etq, neto, fill = rol)) +
        geom_col() + coord_flip() + geom_hline(yintercept = 0) +
        scale_fill_manual(values = pal_rol, drop = FALSE) +
        labs(title = paste0("Expulsores y absorbedores netos (r34) - ", n, " - ", criterio),
             subtitle = paste0("Top ", TOP_N, " por lado. Balance = entradas - salidas (conteos). ",
                               "Clasificacion: test binomial BH, alfa=", ALFA, ", vol>=", MIN_VOL),
             x = NULL, y = "Entradas - salidas (trabajadores)", fill = NULL) +
        theme_minimal(base_size = 10) + theme(legend.position = "bottom")
      ggsave(file.path(dir_c, paste0("balance_neto_", n, ".png")), g,
             width = 11, height = 8, dpi = 200)
    }
  }

  # Top por lado (los de la diapositiva) y estabilidad de roles entre ventanas
  top_tabla <- rbindlist(lapply(names(balances), function(n) {
    b <- balances[[n]]
    rbind(head(b[rol == "Expulsor neto"][order(neto)], TOP_TABLA)[, lado := "Expulsor"],
          head(b[rol == "Absorbedor neto"][order(-neto)], TOP_TABLA)[, lado := "Absorbedor"]
    )[, ventana := n]
  }))
  fwrite(top_tabla[, .(ventana, lado, sector, descripcion, entradas, salidas, neto, vol, p_adj)],
         file.path(dir_c, "top_expulsores_absorbedores.csv"))

  if (length(balances) == 2) {
    cmp <- merge(balances[[1]][, .(sector, descripcion, neto_v1 = neto, rol_v1 = rol)],
                 balances[[2]][, .(sector, neto_v2 = neto, rol_v2 = rol)],
                 by = "sector", all = TRUE)[, dif_neto := neto_v2 - neto_v1]
    fwrite(cmp, file.path(dir_c, "balance_comparado_ventanas.csv"))
    cls   <- c("Expulsor neto", "Absorbedor neto")
    ambos <- cmp[rol_v1 %in% cls & rol_v2 %in% cls]
    cat("\nRoles entre ventanas (", criterio, "): clasificados en ambas =", nrow(ambos),
        "| mismo rol =", ambos[rol_v1 == rol_v2, .N],
        "| invierten el rol =", ambos[rol_v1 != rol_v2, .N], "\n")
    print(ambos[order(rol_v1, neto_v1)])
    fwrite(ambos, file.path(dir_c, "roles_clasificados_en_ambas.csv"))
  }

  # ---- Metricas de red (nodos, enlaces, densidad, grados, centralidad) ----
  met <- lapply(norm, function(nm) metricas_red(nm$conteos))
  res_long <- rbindlist(lapply(names(met), function(n) {
    r <- met[[n]]$resumen
    data.table(metrica = names(r), ventana = n, valor = as.numeric(unlist(r)))
  }))
  res_long[, metrica := factor(metrica, levels = names(met[[1]]$resumen))]
  res_ancho <- dcast(res_long, metrica ~ ventana, value.var = "valor")
  cat("\n--- Metricas de las redes (", criterio, ") ---\n", sep = ""); print(res_ancho)
  fwrite(res_ancho, file.path(dir_c, "metricas_redes.csv"))

  lideres <- rbindlist(lapply(names(met), function(n) {
    cen <- met[[n]]$centralidad
    data.table(ventana = n,
               grado_entrada = lider(cen, "grado_in"), grado_salida = lider(cen, "grado_out"),
               fuerza_entrada = lider(cen, "fuerza_in"), fuerza_salida = lider(cen, "fuerza_out"),
               pagerank = lider(cen, "pagerank"), intermediacion = lider(cen, "intermediacion"))
  }))
  cat("\nSector lider en cada metrica de centralidad:\n"); print(lideres)
  fwrite(lideres, file.path(dir_c, "centralidad_lideres.csv"))
  for (n in names(met))
    fwrite(met[[n]]$centralidad, file.path(dir_c, paste0("centralidad_", n, ".csv")))

  # ---- Intrasectorial vs intersectorial y retencion ----
  ii <- rbindlist(lapply(names(norm), function(n) data.table(ventana = n, intra_inter(norm[[n]]$conteos))))
  cat("\nTransiciones dentro del mismo sector vs entre sectores (", criterio, "):\n", sep = ""); print(ii)
  fwrite(ii, file.path(dir_c, "intra_inter_resumen.csv"))

  ret <- lapply(norm, function(nm) retencion_sector(nm$conteos))
  for (n in names(ret))
    fwrite(ret[[n]][salidas >= MIN_SAL_RETENCION][order(-retencion)],
           file.path(dir_c, paste0("intra_inter_por_sector_", n, ".csv")))
  if (length(ret) == 2) {
    g2 <- merge(ret[[1]][, .(sector, descripcion, salidas_v1 = salidas, ret_v1 = retencion)],
                ret[[2]][, .(sector, salidas_v2 = salidas, ret_v2 = retencion)], by = "sector")
    g2 <- g2[salidas_v1 >= MIN_SAL_GRANDES & salidas_v2 >= MIN_SAL_GRANDES]
    g2[, ret_media := (ret_v1 + ret_v2) / 2]
    setorder(g2, -ret_media)
    fwrite(g2, file.path(dir_c, "retencion_sectores_grandes.csv"))
    cat("\nSectores mas CERRADOS (retencion; >=", MIN_SAL_GRANDES, "salidas en ambas ventanas):\n"); print(head(g2, 4))
    cat("Sectores mas ABIERTOS:\n"); print(tail(g2, 4))
  }

  # ---- Orden comun de sectores (heatmaps y diferencias) ----
  oc <- orden_comun(mats)
  cat("\nHeatmaps: ", length(oc$ord), " sectores con volumen >= ", MIN_VOL_HEATMAP,
      " en alguna ventana (mismo orden en las dos redes)\n", sep = "")
  fwrite(data.table(sector = oc$ord, descripcion = nombre(oc$ord), cluster = oc$cl),
         file.path(dir_c, "heatmap_comun_clusters.csv"))

  if (graficos) {
    vmax <- max(sapply(norm, function(nm) { M0 <- nm$conteos; diag(M0) <- 0
                                            max(log1p(M0[oc$ord, oc$ord])) }))
    for (n in names(norm)) {
      v <- ventanas[[n]]
      ttl <- paste0("Transiciones r34 ", v$ini, "-", v$fin, " (criterio: ", criterio, "), ",
                    length(oc$ord), " sectores, orden comun por cluster")
      heatmap_comun(norm[[n]], balances[[n]], oc, ttl, paste0("heatmap_", n), dir_c, "conteos", vmax)
      heatmap_comun(norm[[n]], balances[[n]], oc, paste0(ttl, " - % de salidas por origen"),
                    paste0("heatmap_", n), dir_c, "origen")
    }
    dibujar_grafos(norm, balances, dir_c, criterio)
  }
  invisible(list(balances = balances, mats = norm, oc = oc, met = met, ret = ret))
}

res <- lapply(setNames(criterios, criterios), analizar)

# ---------------------------------------------------------
# 11) ROBUSTEZ: ¿coinciden los dos criterios en quien expulsa / absorbe?
# ---------------------------------------------------------
if (all(c("gap1", "punta") %in% names(res))) {
  for (n in names(ventanas)) {
    cmp <- merge(res$gap1$balances[[n]][, .(sector, descripcion, neto_gap1 = neto, rol_gap1 = rol)],
                 res$punta$balances[[n]][, .(sector, neto_punta = neto, rol_punta = rol)],
                 by = "sector")
    fwrite(cmp, file.path(out_dir, paste0("balance_comparado_criterios_", n, ".csv")))
    ok <- cmp[rol_gap1 %in% c("Expulsor neto", "Absorbedor neto") &
              rol_punta %in% c("Expulsor neto", "Absorbedor neto")]
    cat("\nVentana", n, ": sectores clasificados por ambos criterios =", nrow(ok),
        "| coinciden en el rol =", ok[, sum(rol_gap1 == rol_punta)],
        "| correl. de saldos netos =", round(cor(cmp$neto_gap1, cmp$neto_punta), 3), "\n")
  }
}

# ---------------------------------------------------------
# 12) COMPARACION v1 vs v2 Y MATRICES DE DIFERENCIAS (v2 - v1)
#    Se calculan sobre TODOS los sectores (celda a celda: mismo par origen -> destino).
#    - conteos:  diferencia de trabajadores (arrastra el cambio de tamano de la muestra)
#    - global:   (prop. global v2 - prop. global v1) * 10.000 -> la mas comparable entre
#                ventanas (corrige que las redes tienen distinto tamano)
#    - origen:   diferencia en puntos porcentuales de la distribucion de destinos;
#                NA si el origen tiene < MIN_SAL_ORIGEN_DIF salidas en alguna ventana
#    El heatmap de diferencias usa los MISMOS sectores y orden que los de cada red.
# ---------------------------------------------------------
comparar_ventanas <- function(criterio) {
  if (length(ventanas) < 2) return(invisible(NULL))
  nm1 <- res[[criterio]]$mats[[1]]; nm2 <- res[[criterio]]$mats[[2]]
  oc  <- res[[criterio]]$oc
  dir_c <- file.path(out_dir, criterio)
  D_cnt  <- nm2$conteos - nm1$conteos
  D_glob <- (nm2$global - nm1$global) * 1e4
  s1 <- rowSums(nm1$conteos); s2 <- rowSums(nm2$conteos)
  D_ori  <- (nm2$origen - nm1$origen) * 100
  D_ori[!(s1 >= MIN_SAL_ORIGEN_DIF & s2 >= MIN_SAL_ORIGEN_DIF), ] <- NA
  for (k in c("cnt", "glob", "ori"))
    fwrite(as.data.table(get(paste0("D_", k)), keep.rownames = "origen"),
           file.path(dir_c, paste0("diferencia_", k, "_v2_menos_v1.csv")))

  # similitud entre las dos redes (sin diagonal)
  o1 <- nm1$conteos; o2 <- nm2$conteos; diag(o1) <- 0; diag(o2) <- 0
  a <- as.vector(o1); b <- as.vector(o2); hay <- a > 0 | b > 0
  cat("\n== Comparacion v1 vs v2 (", criterio, ", sin diagonal) ==\n", sep = "")
  cat("Transiciones entre sectores:", sum(o1), "vs", sum(o2), "\n")
  cat("Correlacion de flujos (Pearson):", round(cor(a, b), 3),
      "| Spearman en celdas con flujo:", round(cor(a[hay], b[hay], method = "spearman"), 3), "\n")
  cat("Enlaces en ambas redes (Jaccard):", round(sum(a > 0 & b > 0) / sum(hay), 3),
      "| solo v1:", sum(a > 0 & b == 0), "| solo v2:", sum(a == 0 & b > 0),
      "| ambos:", sum(a > 0 & b > 0), "\n")
  cat("Distancia de variacion total:", round(0.5 * sum(abs(o1 / sum(o1) - o2 / sum(o2))), 3), "\n")

  # mayores cambios (incluye la diagonal: permanecer en el sector)
  d <- as.data.table(as.table(D_glob)); setnames(d, c("origen", "destino", "dif_pb"))
  d[, `:=`(n_v1 = as.vector(nm1$conteos), n_v2 = as.vector(nm2$conteos))]
  d <- d[n_v1 > 0 | n_v2 > 0]
  d[, `:=`(desc_origen = nombre(origen), desc_destino = nombre(destino))]
  fwrite(d[order(-abs(dif_pb))], file.path(dir_c, "cambios_enlaces_v2_menos_v1.csv"))
  cat("Mayores aumentos (por cada 10.000 transiciones):\n"); print(head(d[order(-dif_pb)], 8))
  cat("Mayores caidas:\n");                                   print(head(d[order(dif_pb)], 8))

  if (!(criterio %in% GRAFICOS_CRITERIOS)) return(invisible(D_glob))

  # heatmap de diferencias: mismos sectores y mismo orden que los heatmaps de cada red
  K <- length(oc$ord)
  Z <- D_glob; diag(Z) <- 0; Z <- Z[oc$ord, oc$ord]
  lim <- as.numeric(quantile(abs(Z[Z != 0]), 0.99))
  Zc  <- pmax(pmin(Z, lim), -lim)
  hov <- matrix(sprintf("Origen %s -> Destino %s: v1=%d, v2=%d, dif=%s por 10.000",
                        etiqueta(rep(oc$ord, times = K)), etiqueta(rep(oc$ord, each = K)),
                        as.integer(nm1$conteos[oc$ord, oc$ord]), as.integer(nm2$conteos[oc$ord, oc$ord]),
                        c(formatC(Z, format = "fg", digits = 3))), K, K)
  esc <- scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                              midpoint = 0, limits = c(-lim, lim))
  ttl <- paste0("Diferencia de transiciones (", ventanas[[2]]$ini, "-", ventanas[[2]]$fin,
                " menos ", ventanas[[1]]$ini, "-", ventanas[[1]]$fin, "), criterio ", criterio,
                ": mismos ", K, " sectores y mismo orden")
  p <- heatmaply(Zc, Rowv = FALSE, Colv = FALSE, scale_fill_gradient_fun = esc,
                 custom_hovertext = hov,
                 xlab = "Sector de destino (r34)", ylab = "Sector de origen (r34)",
                 main = ttl, key.title = "dif. por 10.000 trans.",
                 fontsize_row = 5, fontsize_col = 5, grid_color = "grey95")
  saveWidget(p, file.path(dir_c, "heatmap_diferencia.html"), selfcontained = TRUE)

  d2 <- as.data.table(as.table(Zc)); setnames(d2, c("origen", "destino", "v"))
  d2[, origen := factor(origen, levels = rev(oc$ord))][, destino := factor(destino, levels = oc$ord)]
  c0 <- lineas_cluster(oc$cl)
  gg <- ggplot(d2, aes(destino, origen, fill = v)) + geom_tile() + esc +
    geom_vline(xintercept = c0 + 0.5, colour = "grey30", linewidth = 0.3) +
    geom_hline(yintercept = K - c0 + 0.5, colour = "grey30", linewidth = 0.3) +
    labs(title = paste("Diferencia v2 - v1, criterio", criterio),
         subtitle = "Por cada 10.000 transiciones de cada ventana (rojo = mas peso en v2, azul = menos)",
         x = "Destino (r34)", y = "Origen (r34)", fill = "dif. por 10.000") +
    theme_minimal(base_size = 9) +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 4),
          axis.text.y = element_text(size = 4), panel.grid = element_blank())
  ggsave(file.path(dir_c, "heatmap_diferencia.png"), gg, width = 11, height = 10, dpi = 200)
  invisible(D_glob)
}
for (cr in criterios) comparar_ventanas(cr)

cat("\nListo. Resultados en:", normalizePath(out_dir), "\n")
cat("Para la presentacion (criterio gap1): ", file.path(out_dir, "gap1"), "\n",
    "  metricas_redes.csv, centralidad_lideres.csv, centralidad_v*.csv, grafo_v*.png\n",
    "  intra_inter_resumen.csv, retencion_sectores_grandes.csv\n",
    "  heatmap_v*_conteos.png, heatmap_diferencia.png, heatmap_comun_clusters.csv\n",
    "  top_expulsores_absorbedores.csv, balance_neto_v*.png, roles_clasificados_en_ambas.csv\n", sep = "")

# ---------------------------------------------------------
# 13) SENSIBILIDAD del umbral de volumen minimo (MIN_VOL) del test binomial
#     Misma regla que balance_igraph(): BH sobre TODOS los sectores con movimientos,
#     y se clasifican solo los que tienen vol >= umbral.
# ---------------------------------------------------------
sensibilidad_minvol <- function(criterio, umbrales = c(10, 20, 30, 50, 100)) {
  rbindlist(lapply(names(res[[criterio]]$mats), function(n) {
    M <- res[[criterio]]$mats[[n]]$conteos
    g <- graph_from_adjacency_matrix(M, mode = "directed", weighted = TRUE, diag = FALSE)
    b <- data.table(sector   = V(g)$name,
                    salidas  = strength(g, mode = "out", weights = E(g)$weight),
                    entradas = strength(g, mode = "in",  weights = E(g)$weight))
    b[, `:=`(vol = entradas + salidas, neto = entradas - salidas)]
    b <- b[vol > 0]
    b[, p := mapply(function(e, v) binom.test(e, v, 0.5)$p.value, entradas, vol)]
    b[, p_adj := p.adjust(p, "BH")]                 # igual que en balance_igraph()
    rbindlist(lapply(umbrales, function(u) {
      s  <- b[vol >= u]
      sg <- s[p_adj < ALFA]
      data.table(ventana = n, umbral = u, evaluados = nrow(s), significativos = nrow(sg),
                 expulsores = sg[neto < 0, .N], absorbedores = sg[neto > 0, .N])
    }))
  }))
}

sens <- rbindlist(lapply(criterios, function(cr) sensibilidad_minvol(cr)[, criterio := cr]))
setcolorder(sens, c("criterio", "ventana"))
cat("\nSensibilidad del umbral MIN_VOL:\n"); print(sens)
fwrite(sens, file.path(out_dir, "sensibilidad_min_vol.csv"))
