# Tarea 02 - R Base
# Practica del tutorial de W3Schools

# ===== Tipos de datos =====

x <- 5          # un numero
class(x)        # me dice que tipo es

y <- 5L         # con L es un numero entero
class(y)

z <- "hola"     # texto va entre comillas
class(z)

v <- TRUE       # verdadero o falso
class(v)


# ===== Numeros =====

a <- 10.5
b <- 3L
class(a)
class(b)

# cambiar de tipo
as.integer(a)   # le saca los decimales
as.numeric(b)


# ===== Textos =====

nombre <- "Maria"
nombre

nchar(nombre)              # cuantas letras tiene
grepl("M", nombre)         # tiene una M? (TRUE o FALSE)
paste("Hola", nombre)      # unir textos


# ===== Booleanos y operadores =====

5 > 3      # TRUE
5 == 3     # FALSE
5 != 3     # TRUE (distinto)

10 + 3
10 - 3
10 * 3
10 / 3
10 %% 3    # el resto de la division

TRUE & FALSE   # "y": tienen que ser las dos verdaderas
TRUE | FALSE   # "o": alcanza con una


# ===== If...Else =====

edad <- 20

if (edad >= 18) {
  print("Es mayor de edad")
} else {
  print("Es menor de edad")
}

nota <- 7

if (nota >= 8) {
  print("Muy bien")
} else if (nota >= 4) {
  print("Aprobado")
} else {
  print("Desaprobado")
}


# ===== While =====

# repite mientras la condicion sea verdadera
i <- 1
while (i <= 5) {
  print(i)
  i <- i + 1   # si no sumo, no termina nunca
}

# break corta el bucle
i <- 1
while (i <= 10) {
  if (i == 4) {
    break
  }
  print(i)
  i <- i + 1
}


# ===== For =====

# repite una vez por cada elemento
for (n in 1:5) {
  print(n)
}

frutas <- c("manzana", "banana", "pera")
for (f in frutas) {
  print(f)
}

# next saltea uno
for (f in frutas) {
  if (f == "banana") {
    next
  }
  print(f)
}


# ===== Vectores =====

numeros <- c(4, 8, 15, 16)
numeros
numeros[2]        # el segundo
length(numeros)   # cuantos hay
sort(numeros)     # ordenados


# ===== Listas =====

# una lista puede tener cosas de distinto tipo
mi_lista <- list("hola", 25, TRUE)
mi_lista
mi_lista[[2]]
mi_lista <- append(mi_lista, "chau")   # agregar algo
length(mi_lista)


# ===== Matrices =====

m <- matrix(1:6, nrow = 2, ncol = 3)
m
m[1, 2]   # fila 1, columna 2
m[2, ]    # toda la fila 2
dim(m)    # filas y columnas


# ===== Arrays =====

# como varias matrices apiladas
arr <- array(1:12, dim = c(2, 3, 2))
arr
arr[1, 2, 2]   # fila 1, columna 2, matriz 2


# ===== Data Frames =====

# es como una tabla de Excel
alumnos <- data.frame(
  nombre = c("Ana", "Juan", "Luz"),
  edad = c(20, 22, 21),
  nota = c(8, 6, 9)
)
alumnos
alumnos$nota       # una columna
nrow(alumnos)      # cuantas filas
summary(alumnos)   # resumen


# ===== Factores =====

# sirven para categorias
colores <- factor(c("rojo", "azul", "rojo", "verde", "azul"))
colores
levels(colores)    # las categorias distintas
table(colores)     # cuantas veces aparece cada una