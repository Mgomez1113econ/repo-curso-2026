rm(list = ls())
# TRANSFORMACION DE DATOS -------------------------------------------------
#install.packages("nycflights13") 
library(nycflights13)
library(tidyverse)

tabla_vuelos <- nycflights13::flights
tabla_aerolineas <- nycflights13::airlines
tabla_aeropuertos <- nycflights13::airports

# Ejercicios filas --------------------------------------------------------
##### verbos dplyr que operan sobre filas:  filter(), arrange(), distinct() ###
##EJERCICIO 1

A_1<- tabla_vuelos %>% filter(arr_delay>=120) #Tuve un retraso en la llegada de dos o más horas.
B_1<- tabla_vuelos %>% filter(dest %in%c("IAH","HOU"))#Voló a Houston ( IAHo HOU)
C_1<- tabla_vuelos %>% filter( carrier %in% c("UA","DL","AA"))#Fueron operados por United, American o Delta.
D_1<- tabla_vuelos %>% filter(month %in% 7:9)#Partió en verano (julio, agosto y septiembre).
F_1<- tabla_vuelos %>% filter(dep_delay<=0 & arr_delay>120)#Llegué con más de dos horas de retraso, pero no me fui tarde.
G_1<- tabla_vuelos %>% filter(dep_delay >= 60,dep_delay - arr_delay > 30)#Sufrieron un retraso de al menos una hora, pero recuperaron más de 30 minutos durante el vuelo.

#### EJERCICIO  2
###Ordena flightspara encontrar los vuelos con los mayores retrasos en la salida.
###Encuentra los vuelos que salieron más temprano por la mañana.

A_2 <- tabla_vuelos %>% arrange(desc(dep_delay))                                           
B_2 <- tabla_vuelos %>% arrange(dep_time)                                         

#### EJERCICIO  3
##Ordena flightslos vuelos para encontrar los más rápidos.
##(Sugerencia: Intenta incluir un cálculo matemático dentro de tu función).

A_3 <- tabla_vuelos %>%
  mutate(velocidad=distance/air_time) %>% 
  arrange(desc(velocidad))

###### EJERCICIO 4 
## Hubo vuelos todos los dias de 2013 ?? RTA:SI

A_4 <- tabla_vuelos %>%
  distinct(year, month, day) 
  nrow(A_4)

##### EJERCICIO 5
###¿Qué vuelos recorrieron la mayor distancia? 
 A_5 <- tabla_vuelos %>%
    arrange(desc(distance))

##¿Cuáles recorrieron la menor distancia?  
 B_5 <- tabla_vuelos %>%
   arrange(distance)
 
###### ¿Importa el orden en que se usan filter()y arrange()si se usan ambos?
#####¿Por qué sí o por qué no? Piensa en los resultados y
#####en la cantidad de trabajo que tendrían que realizar las funciones.
 
 
 # El resultado normalmente no cambia porque filter() solo elimina filas y arrange() solo cambia su orden.
 # Sin embargo, el orden de uso puede afectar la eficiencia dependiendo el tamano de la tabla que estes utilizando. 
 # Generalmente es mejor aplicar filter() antes de arrange(), ya que se reduce la cantidad de filas que necesitan ser ordenadas,
 # disminuyendo el trabajo de esta ultima funcion.
 # 

 
 

# Ejercicios COLUMNAS -----------------------------------------------------

 ###Compara dep_time, sched_dep_time, y dep_delay. ¿Cómo esperarías que se relacionen esos tres números?
 
 ## La variable sched_dep_time es la hora programada del vuelo de salida y 
 ## dep_time la hora efectiva de salida , dep_delay es la diferencia entre la salida efectiva y la programada
 ## Si un vuelo sale después de la hora programada, dep_delay será positivo; si sale antes, será negativo; y si sale a tiempo, será cero
 
 
 #dep_delay = dep_time - sched_dep_time ## depende del formato hora que tengan las variables
 
###2_Piensa en tantas maneras como sea posible de seleccionar dep_time, dep_delay, arr_time, y arr_delayde flights.
 
tabla_vuelos %>% select(dep_delay,arr_delay,dep_time,arr_time)
tabla_vuelos %>% select(starts_with("arr"),starts_with("dep")) 

columnas <- c("dep_delay","arr_delay","dep_time","arr_time")
tabla_vuelos %>% select(columnas)
tabla_vuelos %>% select(all_of(columnas))
 
###3_¿Qué ocurre si se especifica el nombre de la misma variable varias veces en una select()llamada?

tabla_vuelos %>% select(dep_time,dep_time,arr_time)
## solo la considera una sola vez 



###4_¿Qué hace la any_of()función? ¿Por qué podría ser útil en combinación con este vector?

variables <- c("year", "month", "day", "dep_delay", "arr_delay")

tabla_vuelos %>% select(any_of(variables))

#####5_¿Te sorprende el resultado de ejecutar el siguiente código? 
# ¿Cómo manejan las funciones auxiliares de selección las mayúsculas y minúsculas por defecto?
#   ¿Cómo puedes cambiar ese valor predeterminado?

tabla_vuelos %>%  select(contains("TIME")) 
## trae las columnas con time , no importa si estan en minuscula
tabla_vuelos %>%  select(contains("TIME",ignore.case=FALSE)) ##sensible a mayusculas y minusculas

######Cambie el nombre air_timepara air_time_minindicar las unidades de medida
##y muévalo al principio del marco de datos.


tabla_vuelos %>% rename(air_time_min=air_time) %>% select(air_time_min,everything())


#####¿Por qué no funciona lo siguiente y qué significa el error?


# tabla_vuelos %>% 
#   select(tailnum) %>% 
#   arrange(arr_delay)


#### solo seleccione la variable tailnum y despues intento ordenar por una variable inexistente


###### Ejercicios de grupos #####
# ¿Qué aerolínea tiene los peores retrasos promedio? 
#   Desafío: ¿puedes diferenciar los efectos de los aeropuertos deficientes de los de las aerolíneas deficientes? 
#   ¿Por qué sí o por qué no? (Pista: piensa en flights |> group_by(carrier, dest) |> summarize(n()))


tabla_vuelos %>% 
  summarize(
    delay = mean(dep_delay, na.rm = TRUE),
    .by = carrier
  ) %>% arrange(desc(delay))

tabla_vuelos %>% 
  summarize(
    delay = mean(dep_delay, na.rm = TRUE),
    .by =c(carrier,dest) 
  ) %>% arrange(desc(delay))###no se puede separar completamente ambos efectos solo con estos agrupamientos, hay otroa factores que pueden influir en los retrasos, el clima por ejemplo



#### Encuentra los vuelos con mayor retraso en la salida hacia cada destino


tabla_vuelos %>%
  group_by(dest) %>%
  filter(dep_delay == max(dep_delay, na.rm = TRUE))



#####¿Cómo varían los retrasos a lo largo del día? Ilustre su respuesta con un gráfico.

library(ggplot2)

tabla_vuelos %>%
  mutate(sched_dep_time = sched_dep_time %/% 100) %>%
  summarize(
    retraso_prom = mean(dep_delay, na.rm = TRUE),
    .by = sched_dep_time
  ) %>%
  ggplot(aes(x = sched_dep_time, y = retraso_prom)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Retraso promedio según la hora programada de salida",
    x = "Hora",
    y = "Retraso promedio (minutos)"
  )

##### ¿Qué sucede si proporcionas algo negativo a n en  slice_min()?

#### Ordena de menor a mayor la variable que elegis y excluye las n filas en negativo que pongas


####Explica qué count()significa 
###en términos de los verbos dplyr que acabas de aprender. ¿Qué hace el sort argumento count()?


##### La función count() es un atajo que combina group_by() y
# summarise(n = n()). Se utiliza para contar la cantidad de observaciones de cada grupo
# definido por una o más variables. 
# El argumento sort = TRUE ordena el resultado en forma descendente según la frecuencia (n),
# mostrando primero los grupos con mayor cantidad de observaciones.



##### Ejercico 6 

df <- tibble(
  x = 1:5,
  y = c("a", "b", "a", "a", "b"),
  z = c("K", "K", "L", "L", "K")
)

### A_va a agrupar la tabla por los unicos valores de la variable y en este caso 
### hara dos grupos a y b

df %>% group_by(y)


#### B_la funcion arrange no agrupa solo ordena por la variable y en este caso es alfabetica y va a ordenar de esa manera

df %>% arrange(y)

##### C_ va a calcular un promedio por cada grupo de la variable y
### por lo tanto va a sacar un promendio para a y otro para b


df %>% group_by(y) %>% summarise(mean_x=mean(x))


####D_ voy a obtener tres promedios el de a segun k y l y el de b que solo esta compuesto x puros k

df %>% 
  group_by(y, z) %>% 
  summarize(mean_x = mean(x))

###E_el argumento groups="drop" desagrupa la agrupacion inicial despues de hacer los
df %>% 
  group_by(y, z) %>% 
  summarize(mean_x = mean(x),.groups = "drop")

### F_el primer caso hace un resumen, comprime los datos segun el grupo y calcula la media, vamos a tener 3 promedios
## en el segundo caso agregamos otra variable como un promedio x grupo pero va a repetir este resultado a cada observacion 


df |>
  group_by(y, z) |>
  summarize(mean_x = mean(x))

df |>
  group_by(y, z) |>
  mutate(mean_x = mean(x))




########################## Ejercicio 19.2.4 #####################

### 19.2.4 Exercises

### 1_ La relación entre `weather` y `airports` es de (1:N).
##Un aeropuerto puede tener muchos registros meteorológicos. La relación se realiza mediante `airports$faa` y `weather$origin`.

###2_ Si `weather` tuviera información de todos los aeropuertos de EE. UU.,
###se podría conectar con `flights` de dos maneras: mediante la variable `origin` y mediante la variable `dest`. `origin` representa el aeropuerto desde donde sale el vuelo y `dest` el aeropuerto al que llega.

###3_ Las variables `year`, `month`, `day`, `hour` y `origin` casi forman
##una clave compuesta para `weather`, 
###pero existe una hora duplicada. Esto ocurre por el cambio de horario de verano a horario estándar. En ese cambio, una hora se repite, por lo que aparecen dos observaciones para la misma combinación de fecha, hora y aeropuerto.

###4_Se podría crear un data frame llamado `special_days` con variables como `month`, `day` y `holiday`, donde se indiquen los días especiales, por ejemplo Navidad o Nochebuena. La clave primaria podría ser `month + day`, ya que identifica un día del año. Se podría relacionar con `flights` utilizando las variables del mes y el dia.

#####5_People se relaciona con Batting y Salarie` mediante playerID. La relación es de (1:N), ya que una persona puede tener varios registros de bateo y varios registros salariales.
###People también se relaciona con `Managers` mediante `playerID`, y `Managers` se relaciona con `AwardsManagers` mediante el mismo identificador.
####Las tablas `Batting`, `Pitching` y `Fielding` contienen información estadística diferente sobre los jugadores. Se pueden relacionar utilizando variables como `playerID`, `yearID` y `teamID`. Por lo tanto, funcionan como tablas paralelas que contienen diferentes tipos de estadísticas de los mismos jugadores.








