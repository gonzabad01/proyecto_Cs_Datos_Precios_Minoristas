# ============================================================
# TP CIENCIA DE DATOS
# 01 - LIMPIEZA Y PREPARACION DE LA BASE
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# DEFINIR LAS RUTAS DE LOS DATOS ORIGINALES
# ------------------------------------------------------------
instub <- "raw/miercoles"

# ------------------------------------------------------------
# IDENTIFICAR LOS ARCHIVOS EN LAS SUBCARPETAS
# ------------------------------------------------------------

rutas_productos <- list.files(
  path = instub,
  pattern = "productos.csv$",
  recursive = TRUE,
  full.names = TRUE
)

rutas_comercio <- list.files(
  path = instub,
  pattern = "comercio.csv$",
  recursive = TRUE,
  full.names = TRUE
)

rutas_sucursales <- list.files(
  path = instub,
  pattern = "sucursales.csv$",
  recursive = TRUE,
  full.names = TRUE
)

#Verificamos haber cargado todo correctamente. 
length(rutas_productos)
length(rutas_comercio)
length(rutas_sucursales)
head(rutas_productos)

dim(productos)

dim(comercio)

dim(sucursales)

# ------------------------------------------------------------
# LEER Y UNIR LOS 16 ARCHIVOS
# ------------------------------------------------------------

productos <- rutas_productos |> 
  map_dfr(~ read.csv(.x, sep = "|", colClasses = "character", quote = "", skipNul = TRUE, fill = TRUE))

comercio <- rutas_comercio|> 
  map_dfr(~ read.csv(.x, sep = "|", colClasses = "character", quote = "", skipNul = TRUE, fill = TRUE))

sucursales <- rutas_sucursales |> 
  map_dfr(~ read.csv(.x, sep = "|", colClasses = "character", quote = "", skipNul = TRUE, fill = TRUE))


# Control de tamaño de las bases 

dim(productos)
dim(comercio)
dim(sucursales)

# ------------------------------------------------------------
# IDENTIFICACION DE DUPLICADOS EN TABLAS SECUNDARIAS
# ------------------------------------------------------------

# Duplicados en comercios

comercio |>
  count(id_comercio, id_bandera) |>
  filter(n > 1)

# Duplicados en sucursales

sucursales |>
  count(id_comercio, id_bandera, id_sucursal) |>
  filter(n > 1)

# ------------------------------------------------------------
# IDENTIFICAR REGISTROS CON IDENTIFICADORES INVALIDOS
# ------------------------------------------------------------

comercio |>
  filter(
    is.na(id_comercio) |
      !str_detect(id_comercio, "^[0-9]+$")
  )

sucursales |>
  filter(
    is.na(id_comercio) |
      !str_detect(id_comercio, "^[0-9]+$")
  )

# Se identificaron registros que no corresponden a comercios
# o sucursales válidas, sino a textos de actualización,
# campos vacíos e información desplazada entre columnas.

# ------------------------------------------------------------
# LIMPIEZA DE REGISTROS INVALIDOS
# ------------------------------------------------------------

# Eliminar registros que no corresponden a comercios válidos

comercio <- comercio |>
  filter(str_detect(id_comercio, "^[0-9]+$"))

# Eliminar registros que no corresponden a sucursales válidas

sucursales <- sucursales |>
  filter(str_detect(id_comercio, "^[0-9]+$"))

# Control de dimensiones luego de la limpieza
dim(comercio)
dim(sucursales)

# Comercios: de 47 a 29 registros.
# Sucursales: de 3.109 a 3.011 registros.
# Se eliminaron 18 y 98 registros inválidos, respectivamente.

# ------------------------------------------------------------
# CONTROL POSTERIOR DE DUPLICADOS
# ------------------------------------------------------------

comercio |>
  count(id_comercio, id_bandera) |>
  filter(n > 1)

sucursales |>
  count(id_comercio, id_bandera, id_sucursal) |>
  filter(n > 1)

# Luego de la limpieza no se detectaron identificadores
# duplicados en ninguna de las dos tablas secundarias.


# ============================================================
# TABLA LIMPIA 
# ============================================================

# ------------------------------------------------------------
# Integración de las 3 variables. 
# ------------------------------------------------------------

sepa_completo <- productos |>
  left_join(
    sucursales,
    by = c("id_comercio", "id_bandera", "id_sucursal")
  ) |>
  left_join(
    comercio,
    by = c("id_comercio", "id_bandera")
  )
sepa_completo <- productos |>
  left_join(sucursales, by = c("id_comercio", "id_bandera", "id_sucursal")) |>
  left_join(comercio, by = c("id_comercio", "id_bandera"))

# Control de dimensiones

dim(sepa_completo)

# Verificar que la integración no multiplique registros

nrow(productos) == nrow(sepa_completo)

# ------------------------------------------------------------
# filtrar provincia y transformar a numero
# ------------------------------------------------------------

buenos_aires <- sepa_completo |> 
  filter(sucursales_provincia == "AR-B") |> 
  mutate(
    across(
      c(productos_precio_lista, 
        productos_precio_referencia, 
        productos_cantidad_presentacion, 
        productos_cantidad_referencia,
        sucursales_latitud, 
        sucursales_longitud),
      ~ as.numeric(str_replace(.x, ",", "."))
    )
  )
dim(buenos_aires)
summary(buenos_aires)

# ------------------------------------------------------------
# Identificación de inconsistencias en precios
# ------------------------------------------------------------

buenos_aires |>
  summarise(
    ceros = sum(productos_precio_lista == 0, na.rm = TRUE),
    negativos = sum(productos_precio_lista < 0, na.rm = TRUE),
    mayores_1M = sum(productos_precio_lista >= 1000000, na.rm = TRUE),
    faltantes = sum(is.na(productos_precio_lista))
  )

# Identificación de productos con precios elevados

buenos_aires |>
  filter(productos_precio_lista >= 1000000) |>
  select(
    comercio_bandera_nombre,
    productos_descripcion,
    productos_precio_lista
  ) |>
  arrange(desc(productos_precio_lista)) |>
  head(20)


# ------------------------------------------------------------
# Depuración de precios inconsistentes
# ------------------------------------------------------------

# Dimensiones antes de la depuración

dim(buenos_aires)

# Aplicación del filtro de precios

buenos_aires <- buenos_aires |>
  filter(
    productos_precio_lista > 0,
    productos_precio_lista < 1000000
  )

# Dimensiones después de la depuración

dim(buenos_aires)

# Identificación de las variables de la base

names(buenos_aires)

# La base correspondiente a la Provincia de Buenos Aires
# contiene inicialmente 5.386.552 observaciones y 41 variables.
#
# No se identificaron precios iguales a cero, negativos
# ni faltantes.
#
# Se detectaron 10.588 registros con precios iguales o
# superiores a $1.000.000. Entre los registros de mayor
# precio se observaron bienes electrónicos de alto valor.
#
# Se mantiene el umbral de exclusión original para acotar
# el universo de análisis.
#
# La base resultante contiene 5.375.964 observaciones
# y 41 variables.


# ------------------------------------------------------------
# Guardado de la base procesada
# ------------------------------------------------------------

saveRDS(
  buenos_aires,
  "input/buenos_aires.rds"
)

# Verificar que el archivo se guardó correctamente
file.exists("input/buenos_aires.rds")

# cantidad de observaciones y variables de la base
glimpse(buenos_aires)

# ------------------------------------------------------------
# Control de duplicados en la base definitiva
# ------------------------------------------------------------

buenos_aires |>
  count(
    id_comercio,
    id_bandera,
    id_sucursal,
    id_producto
  ) |>
  filter(n > 1)

# No se detectaron observaciones duplicadas considerando
# la combinación de id_comercio, id_bandera, id_sucursal
# e id_producto.
# Por lo tanto, no es necesario eliminar registros adicionales.


# ------------------------------------------------------------
# Identificación de valores faltantes
# ------------------------------------------------------------

# Cantidad de valores NA por variable

buenos_aires |>
  summarise(across(everything(), ~ sum(is.na(.x)))) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "cantidad_na"
  ) |>
  print(n = Inf)

# Cantidad de campos vacíos en variables de texto

buenos_aires |>
  summarise(
    across(
      where(is.character),
      ~ sum(str_trim(.x) == "", na.rm = TRUE)
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "cantidad_vacios"
  ) |>
  print(n = Inf)

# No se identificaron valores NA en las 41 variables
# de la base procesada.
#
# Sin embargo, se detectaron campos vacíos en las siguientes
# 10 variables de texto:
#
# productos_marca:                    111.836
# productos_precio_unitario_promo1: 5.065.282
# productos_leyenda_promo1:          5.065.282
# productos_precio_unitario_promo2: 5.162.888
# productos_leyenda_promo2:          5.162.888
# sucursales_numero:                  496.004
# sucursales_observaciones:         5.303.829
# sucursales_barrio:                3.454.002
# sucursales_codigo_postal:               129
# comercio_bandera_url:                 4.912
#
# La variable productos_marca es la única de las siete
# variables principales del análisis que presenta campos
# vacíos, representando el 2,08% de las observaciones.
#
# Los campos vacíos vinculados a promociones no necesariamente
# representan inconsistencias, ya que pueden corresponder
# a productos sin promociones vigentes.
#
# Los restantes campos vacíos corresponden a información
# complementaria de comercios y sucursales que no resulta
# indispensable para los objetivos principales del trabajo.
#
# Se decide conservar la totalidad de las observaciones.
# El análisis y tratamiento específico de valores faltantes
# se desarrollará en la segunda instancia del trabajo.

# ------------------------------------------------------------
# Dimensiones y tipos de variables de la base
# ------------------------------------------------------------

dim(buenos_aires)

tipos <- tibble(
  variable = names(buenos_aires),
  tipo_r = sapply(buenos_aires, function(x) class(x)[1])
)

print(tipos, n = Inf)

# La base definitiva contiene 5.375.964 observaciones
# y 41 variables:
# - 35 variables de tipo character.
# - 6 variables de tipo numeric.
#
# Los identificadores se mantienen como texto, dado que
# cumplen una función de identificación y no representan
# magnitudes numéricas.


# ------------------------------------------------------------
# Diccionario de variables relevantes para el análisis
# ------------------------------------------------------------

diccionario <- tribble(
  ~variable, ~descripcion, ~tipo_estadistico,
  
  "id_comercio",
  "Identificador del comercio",
  "Categórica nominal",
  
  "id_bandera",
  "Identificador de la bandera comercial",
  "Categórica nominal",
  
  "id_sucursal",
  "Identificador de la sucursal",
  "Categórica nominal",
  
  "id_producto",
  "Identificador del producto",
  "Categórica nominal",
  
  "productos_descripcion",
  "Nombre comercial, marca, variedad y contenido del producto",
  "Categórica nominal",
  
  "productos_marca",
  "Marca comercial del producto",
  "Categórica nominal",
  
  "productos_cantidad_presentacion",
  "Cantidad contenida en la presentación del producto",
  "Cuantitativa",
  
  "productos_unidad_medida_referencia",
  "Unidad estándar de medida del producto",
  "Categórica nominal",
  
  "productos_precio_lista",
  "Precio de lista final reportado en pesos argentinos",
  "Cuantitativa continua",
  
  "sucursales_localidad",
  "Localidad donde se encuentra la sucursal",
  "Categórica nominal",
  
  "comercio_bandera_nombre",
  "Nombre de la bandera comercial",
  "Categórica nominal"
)

# Incorporar el tipo de variable en R

diccionario <- diccionario |>
  left_join(tipos, by = "variable")

# Calcular automáticamente los valores faltantes

diccionario <- diccionario |>
  mutate(
    valores_faltantes = map_int(variable, function(v) {
      
      columna <- buenos_aires[[v]]
      
      if (is.character(columna)) {
        sum(is.na(columna) | str_trim(columna) == "")
      } else {
        sum(is.na(columna))
      }
      
    }),
    
    porcentaje_faltantes = round(
      valores_faltantes / nrow(buenos_aires) * 100, 2
    )
  )

# Visualizar el diccionario completo

View(diccionario)


# ------------------------------------------------------------
# Caracterización de la base de datos definitiva
# ------------------------------------------------------------

caracteristicas_base <- tribble(
  ~Caracteristica, ~Descripcion,
  
  "Base de datos",
  "Precios Minoristas - Ministerio de Economía de la Nación",
  
  "Fuente",
  "Sistema Electrónico de Publicidad de Precios (SEPA)",
  
  "Ámbito geográfico",
  "Provincia de Buenos Aires",
  
  "Periodicidad de publicación",
  "Diaria",
  
  "Observaciones",
  as.character(nrow(buenos_aires)),
  
  "Variables totales",
  as.character(ncol(buenos_aires)),
  
  "Variables relevantes para el análisis",
  as.character(nrow(diccionario)),
  
  "Productos distintos",
  as.character(n_distinct(buenos_aires$id_producto)),
  
  "Banderas comerciales",
  as.character(n_distinct(
    buenos_aires$comercio_bandera_nombre
  )),
  
  "Sucursales",
  as.character(n_distinct(
    buenos_aires$id_comercio,
    buenos_aires$id_bandera,
    buenos_aires$id_sucursal
  )),
  
  "Localidades",
  as.character(n_distinct(
    buenos_aires$sucursales_localidad
  )),
  
  "Unidad de observación",
  "Producto comercializado en una sucursal",
  
  "Población de referencia",
  "Productos reportados por los comercios minoristas de PBA"
)

View(caracteristicas_base)


# La base definitiva contiene 5.375.964 observaciones
# y 41 variables, de las cuales 11 fueron identificadas
# como relevantes para los objetivos del trabajo.
#
# El universo de análisis comprende:
# - 72.083 productos distintos.
# - 20 banderas comerciales.
# - 958 sucursales.
# - 269 localidades de la Provincia de Buenos Aires.
#
# La unidad de observación corresponde a un producto
# comercializado en una sucursal determinada.
#
# Esta base constituye el punto de partida común para
# los análisis descriptivos, estadísticos y cuantitativos
# desarrollados posteriormente.