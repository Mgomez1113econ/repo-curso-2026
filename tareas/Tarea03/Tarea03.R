####################### Tarea de graficos 03 ##############
# Capitulo 1  Data visualization

library(tidyverse)
library(palmerpenguins)
library(ggthemes)

# 1.2 Los datos de pinguinos

penguins
glimpse(penguins)   # ver columnas y tipos

# Armar el grafico paso a paso
ggplot(data = penguins)

ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g))

ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point()

# Color por especie
ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g, color = species)) +
  geom_point()

# Agregar linea de tendencia (una por especie)
ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g, color = species)) +
  geom_point() +
  geom_smooth(method = "lm")

# Una sola linea para todos (el color va solo en los puntos)
ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point(mapping = aes(color = species)) +
  geom_smooth(method = "lm")

# Grafico final con forma, titulos y colores para daltonicos
ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point(aes(color = species, shape = species)) +
  geom_smooth(method = "lm") +
  labs(
    title = "Masa corporal y largo de aleta",
    subtitle = "Pinguinos Adelie, Chinstrap y Gentoo",
    x = "Largo de aleta (mm)", y = "Masa corporal (g)",
    color = "Especie", shape = "Especie"
  ) +
  scale_color_colorblind()


#  Ejercicios 1.2.5

# 1. Cuantas filas y columnas tiene penguins?
nrow(penguins)
ncol(penguins)
# Respuesta: tiene 344 filas y 8 columnas

# 2. Que mide bill_depth_mm?
?penguins
# Respuesta: es la profundidad del pico (lo alto del pico), en milimetros

# 3. Grafico de bill_depth_mm vs bill_length_mm
ggplot(penguins, aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point()
# Res: mirando todo junto casi no hay relacion (hasta parece un poco negativa), pero se ven 3 grupos. Dentro de cada grupo (especie), cuando
# el pico es mas largo tambien es mas profundo

# 4. species vs bill_depth_mm
ggplot(penguins, aes(x = species, y = bill_depth_mm)) +
  geom_point()
# Un boxplot se ve mejor:
ggplot(penguins, aes(x = species, y = bill_depth_mm)) +
  geom_boxplot()
# Res: con geom_point los puntos quedan en 3 lineas verticales, uno encima del otro, y no se ve bien la distribucion. El boxplot es mejor. Se ve que Gentoo tiene el pico menos profundo que las otras dos especies

# 5. Por que da error?
# ggplot(data = penguins) + geom_point()
# Respuesta: le faltan x e y (geom_point necesita saber que va en cada eje).
# Arreglado:
ggplot(data = penguins, aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point()

# 6. Que hace na.rm en geom_point?
ggplot(penguins, aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point(na.rm = TRUE)
# Respuesta: na.rm decide que hacer con los NA. Por defecto es FALSE: saca las filas con NA y muestra un aviso. Con TRUE las saca sin avisar

# 7. Agregar un caption
ggplot(penguins, aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point(na.rm = TRUE) +
  labs(caption = "Data come from the palmerpenguins package.")

# 8. Color por bill_depth_mm
ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point(aes(color = bill_depth_mm)) +
  geom_smooth()
# Resp: el color va dentro de geom_point (local). Si lo pongo arriba en ggplot() tambien lo usa geom_smooth y no queda bien. Como es numerica, el color es un degradado

# 9. Primero pensar que va a salir y despues correrlo
ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g, color = island)) +
  geom_point() +
  geom_smooth(se = FALSE)
# Res: pense que iban a salir los puntos de colores por isla y una
# curva por cada isla. Al correrlo salio eso, y sin la banda gris porque se = FALSE la saca

# 10. Se ven distintos estos dos?
ggplot(data = penguins,
       mapping = aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point() +
  geom_smooth()

ggplot() +
  geom_point(data = penguins,
             mapping = aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_smooth(data = penguins,
              mapping = aes(x = flipper_length_mm, y = body_mass_g))
# Respuesta: no, se ven iguales. Usan los mismos datos y las mismas variables; en uno estan en ggplot() para todas las capas y en el otro repetidos en cada capa


# 1.3 Forma corta de escribir

ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point()

# con el pipe |>
penguins |>
  ggplot(aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point()


#1.4 Distribuciones 

# Variable categorica: barras
ggplot(penguins, aes(x = species)) +
  geom_bar()

# Ordenadas de mayor a menor
ggplot(penguins, aes(x = fct_infreq(species))) +
  geom_bar()

# Variable numerica: histograma
ggplot(penguins, aes(x = body_mass_g)) +
  geom_histogram(binwidth = 200)

ggplot(penguins, aes(x = body_mass_g)) +
  geom_histogram(binwidth = 20)

ggplot(penguins, aes(x = body_mass_g)) +
  geom_histogram(binwidth = 2000)

# Densidad
ggplot(penguins, aes(x = body_mass_g)) +
  geom_density()


####Ejercicios 1.4.3 

# 1. Barras con species en el eje y
ggplot(penguins, aes(y = species)) +
  geom_bar()
# Respuesta: las barras quedan acostadas (horizontales), con las especies
# en el eje y y la cantidad en el eje x

# 2. color vs fill
ggplot(penguins, aes(x = species)) +
  geom_bar(color = "red")

ggplot(penguins, aes(x = species)) +
  geom_bar(fill = "red")
# Respuesta: color = "red" pinta solo el borde de las barras y fill = "red" las rellena. Para cambiar el color de las barras sirve mas fill

# 3. Que hace bins en geom_histogram?
ggplot(penguins, aes(x = body_mass_g)) +
  geom_histogram(bins = 10)
# Respuesta: bins es la cantidad de barras del histograma (por defecto 30). Es otra forma de elegir el ancho, en vez de binwidth

# 4. Histograma de carat (diamonds) con distintos binwidth
ggplot(diamonds, aes(x = carat)) +
  geom_histogram(binwidth = 0.01)

ggplot(diamonds, aes(x = carat)) +
  geom_histogram(binwidth = 0.1)

ggplot(diamonds, aes(x = carat)) +
  geom_histogram(binwidth = 1)
# Respuesta: con binwidth = 1 se ve muy poco. Con 0.1 se ve que la mayoria
# de los diamantes son chicos. Con 0.01 se ven picos en numeros redondos
# (0.3, 0.5, 1, 1.5, 2), asi que ese es el que muestra mas


####1.5 Relaciones 

# Numerica y categorica: boxplot
ggplot(penguins, aes(x = species, y = body_mass_g)) +
  geom_boxplot()

ggplot(penguins, aes(x = body_mass_g, color = species)) +
  geom_density(linewidth = 0.75)

ggplot(penguins, aes(x = body_mass_g, color = species, fill = species)) +
  geom_density(alpha = 0.5)

# Dos categoricas: barras apiladas
ggplot(penguins, aes(x = island, fill = species)) +
  geom_bar()

ggplot(penguins, aes(x = island, fill = species)) +
  geom_bar(position = "fill") +
  labs(y = "proportion")

# Dos numericas: puntos
ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point()

# Tres o mas variables
ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point(aes(color = species, shape = island))

# Separar en paneles por isla
ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point(aes(color = species, shape = species)) +
  facet_wrap(~island)


###Ejercicios 1.5.5 

# 1. Que variables de mpg son categoricas y cuales numericas?
glimpse(mpg)
# Respuesta: categoricas: manufacturer, model, trans, drv, fl, class
# (son <chr>). Numericas: displ, year, cyl, cty, hwy (<dbl> o <int>).
# Lo vi con glimpse(mpg)

# 2. hwy vs displ con una tercera variable
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy, color = cty)) +   # numerica
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy, size = cty)) +
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy, color = cty, size = cty)) +
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy, color = class)) + # categorica
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy, shape = drv)) +
  geom_point()
# (shape con una numerica da error, por eso no lo corro)
# Respuesta: a mas displ (motor mas grande), menos hwy (consume mas).
# Con una numerica, color hace un degradado y size cambia el tamaño. Con una categorica, color da un color distinto a cada grupo. shape con una numerica da error; con una categorica funciona

# 3. Que pasa con linewidth?
ggplot(mpg, aes(x = displ, y = hwy, linewidth = cty)) +
  geom_point()
# Respuesta: no cambia nada, porque los puntos no tienen lineas

# 4. La misma variable en varias esteticas
ggplot(mpg, aes(x = displ, y = hwy, color = drv, shape = drv)) +
  geom_point()
# Respuesta: se aplican las dos cosas a la vez y aparece una sola leyenda
# que muestra color y forma juntos

# 5. bill_depth vs bill_length por especie, y con facetas
ggplot(penguins, aes(x = bill_length_mm, y = bill_depth_mm, color = species)) +
  geom_point()

ggplot(penguins, aes(x = bill_length_mm, y = bill_depth_mm)) +
  geom_point() +
  facet_wrap(~species)
# Respuesta: con colores se ve que cada especie forma su propio grupo y
# que dentro de cada especie, a mas largo, mas profundo. Con facetas se ve
# mejor cada especie por separado, pero cuesta mas compararlas entre si

# 6. Por que salen dos leyendas? Arreglado:
ggplot(penguins,
       aes(x = bill_length_mm, y = bill_depth_mm,
           color = species, shape = species)) +
  geom_point() +
  labs(color = "Species", shape = "Species")
# Respuesta: salen dos leyendas porque color y shape tienen titulos distintos. Si les pongo el mismo titulo en labs() se juntan en una

# 7. Que pregunta responde cada uno?
ggplot(penguins, aes(x = island, fill = species)) +
  geom_bar(position = "fill")

ggplot(penguins, aes(x = species, fill = island)) +
  geom_bar(position = "fill")
# Respuesta: el primero responde "en cada isla, que proporcion hay de cada especie?" (Torgersen solo tiene Adelie). El segundo responde "cada especie, en que islas vive?" (Gentoo solo en Biscoe, Chinstrap solo en Dream, Adelie en las tres)


##### 1.6 Guardar graficos

ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point()
ggsave(filename = "penguin-plot.png")


##### Ejercicios 1.6.1 

# 1. Cual grafico se guarda?
ggplot(mpg, aes(x = class)) +
  geom_bar()
ggplot(mpg, aes(x = cty, y = hwy)) +
  geom_point()
ggsave("mpg-plot.png")
# Respuesta: se guarda el ultimo que se hizo (el de puntos), porque ggsave guarda el ultimo grafico que se mostro

# 2. Guardar en PDF
ggsave("mpg-plot.pdf")
?ggsave
# Respuesta: solo hay que cambiar la extension a .pdf. Los formatos que se pueden usar estan en la ayuda de ggsave (argumento device): png, pdf,jpeg, svg, tiff, entre otros