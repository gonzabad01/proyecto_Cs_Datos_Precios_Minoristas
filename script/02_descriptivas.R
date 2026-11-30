# ============================================================
# TP CIENCIA DE DATOS
# 02 - ESTADISTICAS DESCRIPTIVAS Y ANALISIS EXPLORATORIO
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# Carga de la base procesada
# ------------------------------------------------------------

buenos_aires <- readRDS(
  "input/buenos_aires.rds"
)

# Control de dimensiones

dim(buenos_aires)

# Se utiliza la base procesada mediante 01_limpieza.R.
# La misma contiene 5.375.964 observaciones y 41 variables.
#
# A partir de esta base se desarrolla el análisis exploratorio,
# las estadísticas descriptivas y la selección de la canasta
# de productos para el posterior análisis comparativo.

# Ver nombres de las variables
names(buenos_aires)

# Ver estructura y tipo de cada variable
glimpse(buenos_aires)

# Variables relevantes para el análisis: Seleccionamos aquellas variables 
# que serán de utilidad para el estudio de nuetra hipótesis. 

buenos_aires |>
  select(
    productos_descripcion,
    productos_marca,
    productos_cantidad_presentacion,
    productos_unidad_medida_presentacion,
    productos_precio_lista,
    productos_precio_referencia,
    productos_cantidad_referencia,
    productos_unidad_medida_referencia,
    sucursales_barrio,
    sucursales_localidad,
    comercio_bandera_nombre
  ) |>
  glimpse()


# ============================================================
# CANTIDAD DE VALORES DIFERENTES EN VARIABLES IMPORTANTES
# ============================================================
# La base contiene 72.083 productos distintos, asociados
# a 114.455 descripciones y 5.575 marcas identificadas.
#
# La diferencia entre la cantidad de productos y
# descripciones indica que un mismo id_producto puede
# estar asociado a diferentes descripciones comerciales.
#
# En términos geográficos y comerciales, la base comprende:
# - 269 localidades.
# - 20 cadenas comerciales.
# - 958 sucursales.
#
# Las sucursales se identifican mediante la combinación
# de id_comercio, id_bandera e id_sucursal, evitando
# contabilizar como una misma sucursal establecimientos
# que comparten un identificador individual.
#
# Para el conteo de marcas se excluyen los campos vacíos.

resumen_base <- buenos_aires |>
  summarise(
    productos = n_distinct(id_producto),
    
    descripciones = n_distinct(productos_descripcion),
    
    marcas = n_distinct(
      productos_marca[
        !is.na(productos_marca) &
          str_trim(productos_marca) != ""
      ]
    ),
    
    localidades = n_distinct(sucursales_localidad),
    
    cadenas = n_distinct(comercio_bandera_nombre),
    
    sucursales = n_distinct(
      id_comercio,
      id_bandera,
      id_sucursal
    )
  )

View(resumen_base)

# ============================================================
# DISTINTAS DESCRIPCIONES ASOCIADAS AL MISMO ID_PRODUCTO
# ============================================================
# Se identifican productos cuyo id_producto está asociado a más
# de una descripción diferente. Los casos con mayor variación presentan
# hasta 11 descripciones para un mismo ID.
#
# Esto evidencia cierta heterogeneidad en la forma en que los productos
# son descriptos en la base. Sin embargo, estas diferencias no implican
# necesariamente productos distintos, por lo que id_producto se mantiene
# como identificador principal para el análisis.

buenos_aires |>
  group_by(id_producto) |>
  summarise(
    cantidad_descripciones = n_distinct(productos_descripcion),
    .groups = "drop"
  ) |>
  filter(cantidad_descripciones > 1) |>
  arrange(desc(cantidad_descripciones))

# Reviso el producto (7790580199913) con mas de (11) descripciones 
# distintas asociadas. Logramos ver que todas las descripciones se refieren al mismo producto. 
buenos_aires |>
  filter(id_producto == "7790580199913") |>
  distinct(productos_descripcion)

# ============================================================
# ESTRUCTURA POR CADENA 
# observaciones-sucursales-productos
# ============================================================
# Se observan diferencias importantes en la estructura
# comercial de las cadenas relevadas.
#
# Supermercados DIA concentra la mayor cantidad de registros
# (1.832.708) y sucursales (423), mientras que Hipermercado
# Carrefour presenta la mayor variedad de productos
# distintos (33.762).
#
# SuperChangomas, HiperChangomas y Changomas presentan
# una amplia variedad de productos, a pesar de contar
# con una cantidad relativamente reducida de sucursales.
#
# En contraste, DIA y Express presentan una amplia
# presencia territorial, pero un surtido más reducido.
#
# La cantidad de registros de cada cadena está vinculada
# tanto al número de sucursales relevadas como a la
# amplitud del surtido observado.
#
# Estos resultados justifican analizar el surtido y la
# presencia comercial como dimensiones diferenciadas.


resumen_cadenas <- buenos_aires |>
  group_by(comercio_bandera_nombre) |>
  summarise(
    registros = n(),
    
    sucursales = n_distinct(
      paste(id_comercio, id_bandera, id_sucursal)
    ),
    
    productos = n_distinct(id_producto),
    
    .groups = "drop"
  ) |>
  arrange(desc(registros))


# ------------------------------------------------------------
# TABLA RESUMEN
# ------------------------------------------------------------

tabla_resumen_cadenas <- resumen_cadenas |>
  mutate(
    registros = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(registros),
    
    sucursales = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(sucursales),
    
    productos = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(productos)
  )

View(tabla_resumen_cadenas)

# ============================================================
# DISTRIBUCIÓN POR CADENAS
# cantidad de observaciones distintas por cadena relevada.
# ============================================================
# La cantidad de observaciones presenta una distribución muy desigual entre cadenas.
# Supermercados DIA concentra ampliamente la mayor cantidad de registros, seguido por
# Hipermercado Carrefour, COTO CICSA y Cooperativa Obrera.
#
# En el extremo opuesto, cadenas como Farmacity, Axion Energy y DEHEZA presentan
# una participación muy reducida dentro de la base.

distribucion_cadenas <- resumen_cadenas |>
  select(comercio_bandera_nombre, registros) |>
  mutate(
    participacion_pct = round(
      registros / sum(registros) * 100, 2
    )
  ) |>
  arrange(desc(registros)) |>
  mutate(
    registros = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(registros)
  )

View(distribucion_cadenas)


# ============================================================
# CANTIDAD DE SUCURSALES RELEVADAS POR CADENA 
# ============================================================
# La distribución de sucursales es muy desigual entre cadenas.
# Supermercados DIA se destaca ampliamente con 423 sucursales relevadas,
# seguido a distancia por Cooperativa Obrera (91) y Express (77).
#
# La mayoría de las cadenas presenta una cantidad de sucursales bastante
# menor, en muchos casos por debajo de 50. Esto muestra una fuerte
# concentración de la cobertura territorial en pocas cadenas.
#
# Por lo tanto, al comparar precios entre cadenas debe tenerse en cuenta
# que algunas cuentan con una representación mucho mayor en la base que otras.

grafico_sucursales <- resumen_cadenas |>
  ggplot(
    aes(
      x = reorder(comercio_bandera_nombre, sucursales),
      y = sucursales
    )
  ) +
  geom_col() +
  
  geom_text(
    aes(label = sucursales),
    hjust = -0.2,
    size = 3.5
  ) +
  
  coord_flip() +
  labs(
    title = "Cantidad de sucursales relevadas por cadena",
    x = NULL,
    y = "Cantidad de sucursales"
  ) +
  expand_limits(
    y = max(resumen_cadenas$sucursales) * 1.10
  ) +
  theme_minimal()
print(grafico_sucursales)

# ------------------------------------------------------------
# TABLA 
# ------------------------------------------------------------
tabla_sucursales_cadena <- resumen_cadenas |>
  select(
    Cadena = comercio_bandera_nombre,
    Sucursales = sucursales
  ) |>
  mutate(
    `Participación (%)` = round(
      Sucursales / sum(Sucursales) * 100,
      1
    )
  ) |>
  arrange(desc(Sucursales))

View(tabla_sucursales_cadena)

# ============================================================
# CANTIDAD DE PRODUCTOS DISTINTOS POR CADENA
# ============================================================
# La variedad de productos también presenta diferencias importantes entre cadenas.
# Hipermercado Carrefour registra la mayor cantidad de productos distintos,
# seguido por SuperChangomas, HiperChangomas y Changomas.
#
# En contraste, cadenas como Supermercados DIA y Express poseen una cantidad
# de productos distintos considerablemente menor, a pesar de contar con una
# amplia presencia en cantidad de sucursales y observaciones.
#
# Esto muestra que una mayor cantidad de sucursales no implica necesariamente
# una mayor variedad de productos, por lo que ambas dimensiones deben analizarse
# de manera conjunta.

grafico_productos <- resumen_cadenas |>
  ggplot(
    aes(
      x = reorder(comercio_bandera_nombre, productos),
      y = productos
    )
  ) +
  
  geom_col() +
  
  geom_text(
    aes(
      label = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 1
      )(productos)
    ),
    hjust = -0.2,
    size = 3.5
  ) +
  
  coord_flip() +
  
  labs(
    title = "Cantidad de productos distintos por cadena",
    x = NULL,
    y = "Cantidad de productos distintos"
  ) +
  
  expand_limits(
    y = max(resumen_cadenas$productos) * 1.10
  ) +
  
  theme_minimal()
print(grafico_productos)

# ------------------------------------------------------------
# TABLA
# ------------------------------------------------------------
tabla_productos_cadena <- resumen_cadenas |>
  select(
    Cadena = comercio_bandera_nombre,
    Productos = productos
  ) |>
  mutate(
    `Participación (%)` = round(
      Productos / sum(Productos) * 100,
      1
    )
  ) |>
  arrange(desc(Productos)) |>
  mutate(
    Productos = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Productos)
  )

View(tabla_productos_cadena)

# ------------------------------------------------------------
# GRÁFICO DE DISPERSIÓN 
# Cantidad de productos distintos por cantidad de sucursales relevadas. 
# ------------------------------------------------------------
# El gráfico muestra que no existe una relación directa entre la cantidad de
# sucursales de una cadena y la variedad de productos que ofrece.
#
# Supermercados DIA se destaca por tener una cantidad de sucursales muy superior
# al resto, pero presenta una variedad de productos relativamente baja.
#
# En cambio, Carrefour combina una cantidad intermedia de sucursales con la mayor
# cantidad de productos distintos de la base.
#
# La mayoría de las cadenas se concentra en niveles bajos o medios de sucursales,
# pero con diferencias importantes en la amplitud de su surtido.
#
# Esto confirma que expansión territorial y variedad de productos son dimensiones
# diferentes, por lo que deben analizarse de manera conjunta.

grafico_dispersion <- resumen_cadenas |>
  ggplot(
    aes(
      x = sucursales,
      y = productos
    )
  ) +
  geom_point(size = 3) +
  geom_text(
    data = resumen_cadenas |>
      filter(
        comercio_bandera_nombre %in% c(
          "Supermercados DIA",
          "Hipermercado Carrefour"
        )
      ) |>
      mutate(
        etiqueta = if_else(
          comercio_bandera_nombre == "Supermercados DIA",
          "DIA",
          "Carrefour"
        )
      ),
    aes(label = etiqueta),
    nudge_y = 1200,
    size = 4
  ) +
  labs(
    title = "Sucursales y productos distintos por cadena",
    x = "Cantidad de sucursales",
    y = "Cantidad de productos distintos"
  ) +
  theme_minimal()
print(grafico_dispersion)

# ============================================================
# ESTADISTICAS DESCRIPTIVAS DE LA ESTRUCTURA POR CADENA
# ============================================================

# ------------------------------------------------------------
# OBSERVACIONES POR CADENA
# ------------------------------------------------------------
# La cantidad de observaciones por cadena presenta una alta dispersión.
# Mientras que la cadena con menor cantidad de registros aporta 559 observaciones,
# la de mayor participación alcanza 1.832.708 registros.
#
# La mediana se ubica en 141.269 observaciones, por debajo de la media de 268.798,
# lo que indica que algunas cadenas con un volumen muy elevado de registros
# aumentan considerablemente el promedio general.
#
# El desvío estándar de 406.402 confirma una fuerte heterogeneidad en la cantidad
# de información disponible para cada cadena dentro de la base.

estadisticas_observaciones <- resumen_cadenas |>
  summarise(
    Minimo = min(registros),
    Q1 = quantile(registros, 0.25),
    Mediana = median(registros),
    Media = mean(registros),
    Q3 = quantile(registros, 0.75),
    Maximo = max(registros),
    `Desvio estandar` = sd(registros)
  )

tabla_observaciones <- estadisticas_observaciones |>
  pivot_longer(
    cols = everything(),
    names_to = "Indicador",
    values_to = "Valor"
  ) |>
  mutate(
    Indicador = recode(
      Indicador,
      "Minimo" = "Mínimo",
      "Q1" = "Q1 (25%)",
      "Mediana" = "Mediana (50%)",
      "Q3" = "Q3 (75%)",
      "Maximo" = "Máximo"
    ),
    
    Valor = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Valor)
  )

View(tabla_observaciones)

# ------------------------------------------------------------
# SUCURSALES RELEVADAS POR CADENA
# ------------------------------------------------------------

# La cantidad de sucursales relevadas por cadena presenta una alta dispersión.
# La mediana es de 24 sucursales, mientras que la media asciende a 48,
# lo que muestra que algunas cadenas con una presencia muy amplia elevan
# considerablemente el promedio general.
#
# El 50% central de las cadenas se concentra entre 13 y 38 sucursales.
# Sin embargo, el valor máximo alcanza 423 sucursales, muy por encima del
# resto de la distribución.
#
# El desvío estándar de 91 confirma una fuerte heterogeneidad en la cobertura
# de sucursales entre las distintas cadenas relevadas.

estadisticas_sucursales <- resumen_cadenas |>
  summarise(
    minimo = min(sucursales),
    Q1 = quantile(sucursales, 0.25),
    mediana = median(sucursales),
    media = mean(sucursales),
    Q3 = quantile(sucursales, 0.75),
    maximo = max(sucursales),
    desvio = sd(sucursales)
  )

tabla_sucursales <- estadisticas_sucursales |>
  pivot_longer(
    cols = everything(),
    names_to = "Indicador",
    values_to = "Valor"
  ) |>
  mutate(
    Indicador = recode(
      Indicador,
      "minimo" = "Mínimo",
      "Q1" = "Q1 (25%)",
      "mediana" = "Mediana (50%)",
      "media" = "Media",
      "Q3" = "Q3 (75%)",
      "maximo" = "Máximo",
      "desvio" = "Desvío estándar"
    ),
    
    Valor = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Valor)
  )

View(tabla_sucursales)

# ------------------------------------------------------------
# PRODUCTOS DISTINTOS POR CADENA
# ------------------------------------------------------------
# La cantidad de productos distintos por cadena también presenta una
# dispersión considerable. La mediana se ubica en 8.660 productos,
# mientras que la media asciende a 11.344, lo que indica que algunas
# cadenas con surtidos muy amplios elevan el promedio general.
#
# El 50% central de las cadenas presenta entre 4.404 y 14.782 productos
# distintos. Sin embargo, el máximo alcanza 33.762 productos, mostrando
# una diferencia importante respecto de las cadenas con menor variedad.
#
# El desvío estándar de 10.163 confirma una marcada heterogeneidad en
# la amplitud del surtido relevado entre las distintas cadenas.

estadisticas_productos <- resumen_cadenas |>
  summarise(
    minimo = min(productos),
    Q1 = quantile(productos, 0.25),
    mediana = median(productos),
    media = mean(productos),
    Q3 = quantile(productos, 0.75),
    maximo = max(productos),
    desvio = sd(productos)
  )

tabla_productos <- estadisticas_productos |>
  pivot_longer(
    cols = everything(),
    names_to = "Indicador",
    values_to = "Valor"
  ) |>
  mutate(
    Indicador = recode(
      Indicador,
      "minimo" = "Mínimo",
      "Q1" = "Q1 (25%)",
      "mediana" = "Mediana (50%)",
      "media" = "Media",
      "Q3" = "Q3 (75%)",
      "maximo" = "Máximo",
      "desvio" = "Desvío estándar"
    ),
    
    Valor = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Valor)
  )

View(tabla_productos)

# ============================================================
# TOP 10 PRODUCTOS CON MAYOR COBERTURA ENTRE CADENAS
# ============================================================
# Los 10 productos con mayor cobertura aparecen registrados en 18 cadenas,
# lo que indica una presencia muy amplia dentro de la base.
#
# Entre ellos predominan productos de cuidado personal, aunque también
# aparecen bienes de consumo masivo como gaseosa cola. 
#
# La cantidad de sucursales y observaciones es elevada en todos los casos,
# lo que refuerza su representatividad y disponibilidad en distintas cadenas.
#
# Este resultado muestra que existen productos con alta difusión transversal,
# que pueden ser especialmente útiles para construir comparaciones de precios
# entre cadenas.

top10_productos <- buenos_aires |>
  group_by(id_producto) |>
  summarise(
    cadenas = n_distinct(comercio_bandera_nombre),
    sucursales = n_distinct(
      paste(id_comercio, id_bandera, id_sucursal)
    ),
    observaciones = n(),
    .groups = "drop"
  ) |>
  arrange(
    desc(cadenas),
    desc(sucursales),
    desc(observaciones)
  ) |>
  slice_head(n = 10)

top10_productos

# ------------------------------------------------------------
# Analisamos a que productos corresponden ese ranking. 
# ------------------------------------------------------------

descripcion_top10 <- buenos_aires |>
  semi_join(
    top10_productos,
    by = "id_producto"
  ) |>
  count(
    id_producto,
    productos_descripcion
  ) |>
  group_by(id_producto) |>
  slice_max(
    order_by = n,
    n = 1,
    with_ties = FALSE
  ) |>
  ungroup() |>
  select(
    id_producto,
    descripcion = productos_descripcion
  )
View(descripcion_top10)

# ------------------------------------------------------------
# TABLA
# ------------------------------------------------------------
tabla_top10_productos <- top10_productos |>
  left_join(
    descripcion_top10,
    by = "id_producto"
  ) |>
  select(
    descripcion,
    id_producto,
    cadenas,
    sucursales,
    observaciones
  )

View(tabla_top10_productos)

# ============================================================
# TOP 10 LOCALIDADES POR CANTIDAD DE SUCURSALES RELEVADAS
# ============================================================

sucursales_unicas <- buenos_aires |>
  distinct(
    id_comercio,
    id_bandera,
    id_sucursal,
    sucursales_localidad,
    comercio_bandera_nombre
  )
resumen_localidades <- sucursales_unicas |>
  group_by(sucursales_localidad) |>
  summarise(
    sucursales = n(),
    cadenas = n_distinct(comercio_bandera_nombre),
    .groups = "drop"
  ) |>
  arrange(desc(sucursales))

resumen_localidades

# Analisis de las cadenas que figuran como BUENOS AIRES en su localidad. Posible problema 
# de informacion, ya que no es correcto completar de forma genérica con el nombre de la 
# provincia. Indagamos acerca de que sucedio en estos casos. 

sucursales_unicas |>
  filter(
    str_to_upper(str_squish(sucursales_localidad)) == "BUENOS AIRES"
  ) |>
  count(comercio_bandera_nombre, sort = TRUE)

# El problema de la localidad BUENOS AIRES solo figura en la cadena ¨DIA¨
# Para corregir este problema de informacion, utilizaremos el barrio registrado en el caso de la cadena ¨DIA¨
# Mejora de calidad de la variable geografica para el analisis. 


buenos_aires |>
  filter(
    comercio_bandera_nombre == "Supermercados DIA",
    str_to_upper(str_squish(sucursales_localidad)) == "BUENOS AIRES"
  ) |>
  distinct(
    id_comercio,
    id_bandera,
    id_sucursal,
    sucursales_barrio,
    sucursales_provincia
  ) |>
  count(
    sucursales_provincia,
    sucursales_barrio,
    sort = TRUE
  )
# Utilizamos localidades para ubicar a la sucursal. 
# Salvo del caso de cadena DIA que utilizamos el barrio para evitar el problema de 
# información geográfica. 

sucursales_geo <- buenos_aires |>
  distinct(
    id_comercio,
    id_bandera,
    id_sucursal,
    comercio_bandera_nombre,
    sucursales_localidad,
    sucursales_barrio
  ) |>
  mutate(
    localidad_analisis = case_when(
      comercio_bandera_nombre == "Supermercados DIA" &
        str_to_upper(str_squish(sucursales_localidad)) == "BUENOS AIRES" ~
        sucursales_barrio,
      
      TRUE ~ sucursales_localidad
    ),
    
    localidad_analisis = str_to_upper(
      str_squish(localidad_analisis)
    )
  )

resumen_localidades <- sucursales_geo |>
  group_by(localidad_analisis) |>
  summarise(
    sucursales = n(),
    cadenas = n_distinct(comercio_bandera_nombre),
    .groups = "drop"
  ) |>
  arrange(desc(sucursales))

resumen_localidades |>
  slice_head(n = 15)

View(resumen_localidades)

# Mar del Plata es la localidad con mayor cantidad de sucursales relevadas,
# con 48 establecimientos, seguida por Bahía Blanca (30), La Plata (28)
# y Quilmes (27).
#
# A partir de allí, la cantidad de sucursales disminuye de forma progresiva,
# con valores entre 12 y 23 para el resto de las localidades del top 10.
#
# Esto muestra que la cobertura territorial de la base no es homogénea:
# algunas localidades concentran una mayor presencia de cadenas y sucursales,
# por lo que cuentan con mayor cantidad de información disponible para el análisis.

top10_localidades <- resumen_localidades |>
  slice_head(n = 10)

grafico_localidades <- top10_localidades |>
  ggplot(
    aes(
      x = reorder(localidad_analisis, sucursales),
      y = sucursales
    )
  ) +
  geom_col() +
  geom_text(
    aes(label = sucursales),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  expand_limits(
    y = max(top10_localidades$sucursales) * 1.10
  ) +
  labs(
    title = "Top 10 localidades por cantidad de sucursales relevadas",
    x = NULL,
    y = "Cantidad de sucursales"
  ) +
  theme_minimal()

print(grafico_localidades)

# ------------------------------------------------------------
# TABLA TOP 10 
# ------------------------------------------------------------

tabla_localidades <- top10_localidades |>
  select(
    Localidad = localidad_analisis,
    Sucursales = sucursales,
    Cadenas = cadenas
  )

View(tabla_localidades)



#==========================================================================
# PRECIOS 
#==========================================================================
# La distribución de precios presenta una marcada asimetría hacia valores altos.
# La mediana es de $4.500, mientras que la media asciende a $13.906,
# lo que indica que existen precios elevados que empujan el promedio hacia arriba.
#
# El 50% central de los registros se encuentra entre $2.500 y $9.305.
# A partir de los percentiles superiores se observa una fuerte dispersión:
# el P95 alcanza $36.400 y el P99 llega a $199.999.
#
# El valor máximo de $999.999 y el elevado desvío estándar de $56.754,73 reflejan la presencia
# de productos de alto valor dentro de la base.
# Por lo tanto, la mediana resulta más representativa que la media para describir
# el nivel típico de precios del conjunto.

resumen_precios <- buenos_aires |>
  summarise(
    observaciones = n(),
    minimo = min(productos_precio_lista, na.rm = TRUE),
    q1 = quantile(productos_precio_lista, 0.25, na.rm = TRUE),
    mediana = median(productos_precio_lista, na.rm = TRUE),
    media = mean(productos_precio_lista, na.rm = TRUE),
    q3 = quantile(productos_precio_lista, 0.75, na.rm = TRUE),
    maximo = max(productos_precio_lista, na.rm = TRUE),
    desvio = sd(productos_precio_lista, na.rm = TRUE)
  )
resumen_precios
View(resumen_precios)

# Percentiles 
percentiles_precios <- buenos_aires |>
  summarise(
    p90 = quantile(productos_precio_lista, 0.90, na.rm = TRUE),
    p95 = quantile(productos_precio_lista, 0.95, na.rm = TRUE),
    p99 = quantile(productos_precio_lista, 0.99, na.rm = TRUE)
  )

percentiles_precios

# ------------------------------------------------------------
# TABLA RESUMEN DE PRECIOS 
# ------------------------------------------------------------

tabla_resumen_precios <- tibble(
  Indicador = c(
    "Observaciones",
    "Mínimo",
    "Q1 (25%)",
    "Mediana (50%)",
    "Media",
    "Q3 (75%)",
    "P90",
    "P95",
    "P99",
    "Máximo",
    "Desvío estándar"
  ),
  
  Valor = c(
    scales::label_number(big.mark = ".", decimal.mark = ",")(
      resumen_precios$observaciones
    ),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(resumen_precios$minimo),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(resumen_precios$q1),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(resumen_precios$mediana),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ ",
      accuracy = 1
    )(resumen_precios$media),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(resumen_precios$q3),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(percentiles_precios$p90),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(percentiles_precios$p95),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(percentiles_precios$p99),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ "
    )(resumen_precios$maximo),
    
    scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$ ",
      accuracy = 1
    )(resumen_precios$desvio)
  )
)

tabla_resumen_precios
View(tabla_resumen_precios)

# ------------------------------------------------------------
# ANÁLISIS DE MÁXIMOS Y MÍNIMOS
# ------------------------------------------------------------
# Se identificaron valores extremos en la variable precio. Los registros con 
# precios cercanos a cero fueron considerados potenciales errores de 
# carga por resultar económicamente inconsistentes (productos que describen
# un menu de comida de asociados a las cadenas ¨CHANGOMAS¨. En cambio, los valores máximos 
# corresponden en varios casos a bienes durables de alto valor, como electrodomésticos y 
# productos tecnológicos.

#
# PRODUCTOS CON PRECIO IGUAL A $0.1
#
productos_precio_cero <- buenos_aires |>
  filter(productos_precio_lista == 0.1) |>
  select(
    id_producto,
    productos_descripcion,
    productos_marca,
    comercio_bandera_nombre,
    sucursales_localidad,
    productos_precio_lista
  ) |>
  arrange(
    productos_descripcion,
    comercio_bandera_nombre
  )

View(productos_precio_cero)

#
# PRODUCTOS CON PRECIO MAXIMO IGUAL A $999.999
#
productos_precio_maximo <- buenos_aires |>
  filter(productos_precio_lista == max(productos_precio_lista, na.rm = TRUE)) |>
  select(
    id_producto,
    productos_descripcion,
    productos_marca,
    comercio_bandera_nombre,
    sucursales_localidad,
    productos_precio_lista
  ) |>
  arrange(
    productos_descripcion,
    comercio_bandera_nombre
  )

View(productos_precio_maximo)


# ------------------------------------------------------------
# HISTOGRAMA DE PRECIOS
# ------------------------------------------------------------
# Gráficamente se observa una fuerte concentración de registros en los
# primeros intervalos de precios y una disminución progresiva de la frecuencia
# a medida que aumenta el valor.
#
# La distribución presenta una cola larga hacia la derecha, con cada vez menos
# observaciones en los rangos de precios elevados. El recorte en el percentil 95
# permite visualizar con mayor claridad esta concentración sin que los valores
# extremos distorsionen la escala del gráfico.

grafico_histograma_precios <- buenos_aires |>
  filter(productos_precio_lista <= 36400) |>
  ggplot(
    aes(
      x = productos_precio_lista,
      y = after_stat(count / sum(count))
    )
  ) +
  geom_histogram(
    binwidth = 1000,
    boundary = 0
  ) +
  geom_vline(
    xintercept = 4500,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = 13906.35,
    linetype = "dotted"
  ) +
  annotate(
    "text",
    x = 4500,
    y = Inf,
    label = "Mediana: $4.500",
    vjust = 1.5,
    hjust = -0.1,
    size = 3.5
  ) +
  annotate(
    "text",
    x = 13906.35,
    y = Inf,
    label = "Media: $13.906",
    vjust = 3,
    hjust = -0.1,
    size = 3.5
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  scale_x_continuous(
    breaks = seq(0, 35000, 5000),
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      prefix = "$"
    )
  ) +
  labs(
    title = "Distribución de los precios de lista",
    subtitle = "Precios hasta el percentil 95 ($36.400)",
    x = "Precio de lista",
    y = "Porcentaje de registros analizados"
  ) +
  theme_minimal()
print(grafico_histograma_precios)

# ============================================================
# SELECCIÓN DE CANDIDATOS PARA LA CANASTA DE 50 PRODUCTOS
# ============================================================
# Para construir la canasta se identifican productos de consumo masivo
# presentes en las cadenas relevadas.
#
# La búsqueda se concentra en categorías de uso cotidiano de los hogares:
# alimentos, bebidas, limpieza y cuidado personal.
#
# Para cada producto se analiza su presencia entre cadenas, cantidad de
# sucursales y número de observaciones. Estos indicadores permiten priorizar
# productos con amplia disponibilidad y mayor potencial de comparación.

total_cadenas <- n_distinct(
  buenos_aires$comercio_bandera_nombre
)

total_cadenas


# ------------------------------------------------------------
# PRODUCTOS CANDIDATOS
# ------------------------------------------------------------

candidatos_canasta <- buenos_aires |>
  filter(
    str_detect(
      str_to_upper(productos_descripcion),
      paste0(
        
        # ALIMENTOS 
        "YERBA|LECHE|FIDEO|ACEITE|HARINA|ARROZ|",
        "AZUCAR|AZÚCAR|SAL |CAFE|CAFÉ|TE |TÉ |",
        "GALLETITA|CACAO|CHOCOLATE|MERMELADA|",
        "MAYONESA|PURE DE TOMATE|PURÉ DE TOMATE|",
        "ATUN|ATÚN|ARVEJA|SALCHICHA|",
        "MANTECA|DULCE DE LECHE|QUESO|YOGUR|",
        "TOSTADA|PAN |PURE DE PAPA|PURÉ DE PAPA|",
        "POLENTA|TAPA.*EMPANADA|CALDO|",
        
        # BEBIDAS
        "JUGO|TONICA|TÓNICA|AGUA SABORIZADA|GASEOSA|",
        
        # LIMPIEZA 
        "LAVANDINA|DETERGENTE|SUAVIZANTE|",
        "LIMPIADOR|DESINFECTANTE|ESPONJA|FIBRA|",
        "GUANTE|INSECTICIDA|RAID|AROMATIZANTE|",
        "PAÑUELO",
        
        # CUIDADO PERSONAL
        "SHAMPOO|TALCO|DENTIFRICO|DENTÍFRICO|",
        "JABON.*TOCADOR|JABÓN.*TOCADOR|",
        "DESODORANTE|CEPILLO.*DIENTE|",
        "PRESTOBARBA|MAQUINA.*AFEITAR|",
        "MÁQUINA.*AFEITAR|HISOPO"
      )
    )
  ) |>
  
  group_by(id_producto) |>
  
  summarise(
    descripcion = first(productos_descripcion),
    marca = first(productos_marca),
    
    cadenas = n_distinct(
      comercio_bandera_nombre
    ),
    
    sucursales = n_distinct(
      paste(
        id_comercio,
        id_bandera,
        id_sucursal
      )
    ),
    
    observaciones = n(),
    
    .groups = "drop"
  ) |>
  
  mutate(
    cobertura_pct = round(
      cadenas / total_cadenas * 100,
      1
    )
  ) |>
  
  arrange(
    desc(cadenas),
    desc(sucursales),
    desc(observaciones)
  )

View(candidatos_canasta)


# ------------------------------------------------------------
# CANASTA PRESELECCIONADA DE 50 PRODUCTOS
# ------------------------------------------------------------
# A partir del análisis de cobertura se realiza una primera selección
# de 50 productos de consumo habitual.
#
# La selección busca combinar diferentes categorías de consumo y mantener
# productos claramente identificables mediante un id_producto único,
# evitando comparar artículos diferentes entre cadenas.

canasta_50 <- tribble(
  ~producto, ~id_producto,
  
  "Yerba mate Amanda tradicional 500 g",       "7792710000182",
  "Leche La Serenisima 3% 1 L",                "7790742363008",
  "Fideos Lucchetti tallarin 500 g",            "7790070336118",
  "Aceite Cañuelas girasol 1,5 L",              "7792180001665",
  "Harina Favorita 000 1 kg",                   "7790070562258",
  "Arroz Ala largo fino 1 kg",                  "7791120031557",
  "Coca-Cola 2,25 L",                           "7790895000997",
  "Mayonesa Natura 500 g",                      "7791866001364",
  "Salchichas Paladini x6",                     "7790079010828",
  "Pure de tomate La Campagnola 530 g",         "7790580138868",
  "Atun La Campagnola natural 170 g",           "7790580131364",
  "Azucar Ledesma 1 kg",                        "7792540250450",
  "Sal fina Celusal 500 g",                     "7790072002080",
  "Cafe Dolca Original 170 g",                  "8445291082212",
  "Chocolinas 250 g",                           "7790040143234",
  "Te La Virginia 25 saquitos",                 "7790150211908",
  "Toddy 180 g",                                "7790380023401",
  "Mermelada Arcor durazno 454 g",              "7790580132163",
  "Manteca La Serenisima 200 g",                "7793940054006",
  "Dulce de leche La Serenisima 400 g",         "7790742625304",
  "Queso CasanCrem 290 g",                      "7791337061361",
  "Yogur Ser vainilla 190 g",                   "7791337007246",
  "Tapas empanadas La Salteña criolla x22",     "7790236018353",
  "Arvejas Arcor 300 g",                        "7790580132392",
  "Tostadas Tosti clasicas 200 g",              "7794529041608",
  "Pure de papas Maggi 125 g",                  "8445290993021",
  "Polenta Presto Pronta 490 g",                "7790580138738",
  "Jugo Cepita naranja 1 L",                    "7790895648267",
  "Schweppes tonica 310 ml",                    "7790895003202",
  "Levite pomelo 500 ml",                       "7798062548686",
  "Chocolate Aguila para taza 150 g",           "7790407031273",
  "Caldo Knorr verdura x12",                    "7794000008557",
  "Tomate perita Arcor 400 g",                  "7790580567903",
  "Pate Swift 85 g",                            "7790360720382",
  "Endulzante Hileret 200 ml",                  "7790490998002",
  "Cindor 1 L",                                 "7791337007253",
  "Talco corporal Algabo 180 g",                "7791274198045",
  "Lavandina Ayudin 1 L",                       "7790132098459",
  "Detergente Magistral 500 ml",                "7790990003039",
  "Suavizante Comfort 500 ml",                  "7891150000971",
  "Limpiador Ayudin lavanda 900 ml",            "7793253004699",
  "Desinfectante Cif aerosol",                  "7791290795778",
  "Esponja Virulana multiuso",                  "7794440003341",
  "Raid aerosol 370 cc",                        "7790520997623",
  "Aromatizante Poett lavanda 360 ml",          "7793253004231",
  "Colgate Triple Accion 90 g",                 "7509546686523",
  "Jabon Dove Original 90 g",                   "7791293051208",
  "Desodorante Axe Marine 150 ml",              "7791293043791",
  "Cepillo dental Colgate x2",                  "7509546690315",
  "Hisopos Q-Soft x75",                         "7790773007063"
)

# Validaciones 
# Verificamos que la canasta contenga exactamente 50 productos
nrow(canasta_50)
# Verificamos que los 50 identificadores sean diferentes
n_distinct(canasta_50$id_producto)
# Verificamos que no existan productos duplicados
anyDuplicated(canasta_50$id_producto)

# ------------------------------------------------------------
# EVALUACIÓN DE COBERTURA DE LA CANASTA PRESELECCIONADA
# ------------------------------------------------------------
# Evaluamos cuántos de los 50 productos se encuentran disponibles en cada
# cadena, junto con la cantidad de sucursales y observaciones asociadas.
#
# Este análisis permite identificar las cadenas con mayor cobertura de la
# canasta inicial y detectar aquellos productos que limitan la comparación
# entre cadenas.

cobertura_canasta_cadenas <- buenos_aires |>
  semi_join(
    canasta_50,
    by = "id_producto"
  ) |>
  group_by(comercio_bandera_nombre) |>
  summarise(
    productos_canasta = n_distinct(id_producto),
    
    sucursales = n_distinct(
      paste(id_comercio, id_bandera, id_sucursal)
    ),
    
    observaciones = n(),
    
    .groups = "drop"
  ) |>
  mutate(
    cobertura_pct = round(
      productos_canasta / 50 * 100,
      1
    )
  ) |>
  arrange(
    desc(productos_canasta),
    desc(sucursales)
  )

View(cobertura_canasta_cadenas)


# ------------------------------------------------------------
# 14 CADENAS CON MAYOR COBERTURA
# ------------------------------------------------------------
# Se seleccionan las 14 cadenas con mayor cobertura de la canasta
# preseleccionada.
#
# El objetivo es trabajar con un conjunto amplio de cadenas que permita
# realizar comparaciones de precios sobre una base suficientemente homogénea.

cadenas_top14 <- cobertura_canasta_cadenas |>
  slice_head(n = 14) |>
  pull(comercio_bandera_nombre)

cadenas_top14

# ------------------------------------------------------------
# IDENTIFICACIÓN DE PRODUCTOS FALTANTES
# ------------------------------------------------------------
# Analizamos qué productos de la canasta preseleccionada no se encuentran
# presentes en alguna de las 14 cadenas seleccionadas.
#
# El objetivo es identificar los productos que impiden alcanzar una
# cobertura completa y evaluar posibles reemplazos dentro de la misma
# lógica de consumo.

productos_por_cadena <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_top14
  ) |>
  semi_join(
    canasta_50,
    by = "id_producto"
  ) |>
  distinct(
    comercio_bandera_nombre,
    id_producto
  )

productos_faltantes_top14 <- tidyr::crossing(
  comercio_bandera_nombre = cadenas_top14,
  canasta_50
) |>
  anti_join(
    productos_por_cadena,
    by = c(
      "comercio_bandera_nombre",
      "id_producto"
    )
  ) |>
  arrange(
    comercio_bandera_nombre,
    producto
  )

View(productos_faltantes_top14)

# ------------------------------------------------------------
# BUSQUEDA DE ALTERNATIVAS PARA MEJORAR COBERTURA
# ------------------------------------------------------------
# Se buscan productos alternativos presentes en las 14 cadenas seleccionadas.
#
# Para cada producto se verifica su presencia en las 14 cadenas y se priorizan
# aquellos con mayor cantidad de sucursales y observaciones.
#
# Estos productos se utilizan como posibles reemplazos de los artículos de
# menor cobertura de la canasta preseleccionada, buscando mantener una
# composición diversa y representativa del consumo cotidiano.


productos_cobertura_14 <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_top14
  ) |>
  group_by(id_producto) |>
  summarise(
    descripcion = first(productos_descripcion),
    marca = first(productos_marca),
    
    cadenas = n_distinct(
      comercio_bandera_nombre
    ),
    
    sucursales = n_distinct(
      paste(
        id_comercio,
        id_bandera,
        id_sucursal
      )
    ),
    
    observaciones = n(),
    
    .groups = "drop"
  ) |>
  filter(
    cadenas == 14
  ) |>
  arrange(
    desc(sucursales),
    desc(observaciones)
  )

View(productos_cobertura_14)

# Buscamos aumentar la cobertura de determinados productos para poder lograr una comparacion entre cadenas 
# y posterior analisis mas enriquecedor. 
# Como candidatos a reemplazar porductos menor cobertura en canasta_50 tenemos:
# 7790520995285 - Desinfectante aerosol Original Lysoform 360 cm3
# 7791290792012 - Jabon liquido para ropa Ecolavado Ala 800 cm3
# 7799155000197 - Agua mineral sin gas Villavicencio 2000 cm3
# 7790250015840 - Papel higienico Higienol Max Aloe 4 x 40 m
# 7793360131547 - Mermelada BC ciruela 390 g
# 7798338291070 - Crema de leche clasica Las Tres Niñas 200 cm3
# 7790670050650 - Hamburguesa carne vacuna clasica Paty x4 320 g
# 7794000005884 - Sopa crema de zapallo Knorr 70 g
# 7790813110401 - Levadura fresca prensada Calsa 50 g
# 7790199604587 - Avena tradicional Morixe 400 g
# 7794000006362 - Pure de papas Knorr 125 g
# 7790010002660 - Toalla higienica Siempre Libre normal con alas x16
# 7790070622037 - Tapa pascualina criolla La Salteña x2 400 g
# 7791293045733 - Shampoo Sedal Ceramidas Hidratante 340 cm3
# 7509546075242 - Cepillo dental Colgate Super Flex x2
# 7790740000486 - Acondicionador Plusbelle Esencia Restauración 970 cm3
#
# Los reemplazos se realizan priorizando productos que mantengan la diversidad
# de categorías de la canasta y que se encuentren disponibles en la totalidad
# de las cadenas seleccionadas.


# ------------------------------------------------------------
# CANASTA DEFINITIVA DE 50 PRODUCTOS 
# ------------------------------------------------------------
# A partir de los ajustes de cobertura se construye la canasta definitiva,
# compuesta por 50 productos únicos de consumo masivo.
#
# Como criterio final, todos los productos seleccionados deben estar presentes
# en las 14 cadenas utilizadas para el análisis comparativo.
#
# De esta manera, las diferencias de precios observadas posteriormente no
# estarán originadas por diferencias en la composición de la canasta.

canasta_50_actualizada <- tibble::tribble(
  ~producto, ~id_producto,
  
  # ALIMENTOS  
  "Yerba Amanda tradicional 500 g",                         "7792710000182",
  "Leche La Serenisima entera 3% 1 L",                     "7790742363008",
  "Fideos Lucchetti tallarin 500 g",                        "7790070336118",
  "Aceite Cañuelas girasol 1,5 L",                          "7792180001665",
  "Harina Favorita 000 1 kg",                               "7790070562258",
  "Arroz Ala largo fino 1 kg",                              "7791120031557",
  "Coca-Cola 2,25 L",                                       "7790895000997",
  "Mayonesa Natura 500 g",                                  "7791866001364",
  "Salchichas Paladini 225 g",                              "7790079010828",
  "Pure de tomate La Campagnola 530 g",                     "7790580138868",
  "Atun al natural La Campagnola 170 g",                    "7790580131364",
  "Avena tradicional Morixe 400 g",                         "7790199604587",
  "Sal fina Celusal 500 g",                                 "7790072002080",
  "Cafe instantaneo Dolca Original 170 g",                  "8445291082212",
  "Galletitas Chocolinas 250 g",                            "7790040143234",
  "Te La Virginia 25 saquitos",                             "7790150211908",
  "Sopa crema de zapallo Knorr 70 g",                       "7794000005884",
  "Mermelada BC ciruela 390 g",                             "7793360131547",
  "Manteca La Serenisima 200 g",                            "7793940054006",
  "Dulce de leche La Serenisima 400 g",                     "7790742625304",
  "Crema de leche Las Tres Niñas 200 cm3",                  "7798338291070",
  "Yogur Ser vainilla 190 g",                               "7791337007246",
  "Tapa pascualina criolla La Salteña x2 400 g",            "7790070622037",
  "Levadura fresca Calsa 50 g",                             "7790813110401",
  "Hamburguesas Paty clasicas x4 320 g",                    "7790670050650",
  "Pure de papas Knorr 125 g",                              "7794000006362",
  "Polenta Presto Pronta 490 g",                            "7790580138738",
  "Jugo Cepita naranja 1 L",                                "7790895648267",
  "Agua mineral Villavicencio sin gas 2 L",                 "7799155000197",
  "Agua saborizada Levite pomelo 500 ml",                   "7798062548686",
  "Alimento en polvo a base de cacao Nesquik 800 g",        "8445291121904",
  "Caldo Knorr verdura x12",                                "7794000008557",
  "Tomate perita Arcor 400 g",                              "7790580567903",
  "Pate Swift 85 g",                                        "7790360720382",
  "Leche chocolatada Cindor 1 L",                           "7791337007253",
  
  # LIMPIEZA
  "Lavandina Ayudin 1 L",                                   "7790132098459",
  "Detergente Magistral 500 ml",                            "7790990003039",
  "Jabon liquido para ropa Ala 800 cm3",                    "7791290792012",
  "Limpiador Ayudin lavanda 900 ml",                        "7793253004699",
  "Desinfectante aerosol Lysoform Original 360 cm3",        "7790520995285",
  "Papel higienico Higienol Max Aloe 4 x 40 m",             "7790250015840",
  "Aromatizante Poett lavanda 360 ml",                      "7793253004231",
  
  # CUIDADO PERSONAL
  "Shampoo Sedal Ceramidas Hidratante 340 cm3",             "7791293045733",
  "Acondicionador Plusbelle 970 cm3",                       "7790740000486",
  "Dentifrico Colgate Triple Accion 90 g",                  "7509546686523",
  "Jabon de tocador Dove Original 90 g",                    "7791293051208",
  "Desodorante Axe Marine aerosol 150 ml",                  "7791293043791",
  "Cepillo dental Colgate Super Flex x2",                   "7509546075242",
  "Toalla higienica Siempre Libre con alas x16",            "7790010002660",
  "Algodon comun Estrella 75 g",                            "7790064000261"
)

# Validamos que la canasta contenga 50 productos
nrow(canasta_50_actualizada)
# Validamos que existan 50 productos diferentes
n_distinct(canasta_50_actualizada$id_producto)
# Validamos que no existan identificadores duplicados
anyDuplicated(canasta_50_actualizada$id_producto)


# ------------------------------------------------------------
# VALIDACIÓN FINAL DE COBERTURA
# ------------------------------------------------------------
# La canasta definitiva alcanza una cobertura del 100% en las 14 cadenas
# seleccionadas: los 50 productos se encuentran presentes en todas ellas.
#
# Esto permite trabajar con una canasta homogénea y comparable, eliminando
# diferencias derivadas de la ausencia de productos en determinadas cadenas.
#
# Si bien la cantidad de sucursales y observaciones varía entre cadenas,
# la composición de la canasta permanece constante para todas ellas.

cobertura_actualizada <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_top14
  ) |>
  semi_join(
    canasta_50_actualizada,
    by = "id_producto"
  ) |>
  group_by(comercio_bandera_nombre) |>
  summarise(
    productos_canasta = n_distinct(id_producto),
    
    sucursales = n_distinct(
      paste(id_comercio, id_bandera, id_sucursal)
    ),
    
    observaciones = n(),
    
    .groups = "drop"
  ) |>
  mutate(
    cobertura_pct = round(
      productos_canasta / 50 * 100,
      1
    )
  ) |>
  arrange(
    desc(productos_canasta),
    desc(sucursales)
  )

View(cobertura_actualizada)

# ------------------------------------------------------------
# TABLA FINAL DE COBERTURA DE LA CANASTA
# ------------------------------------------------------------
# La canasta definitiva presenta una cobertura completa en las 14 cadenas
# seleccionadas, con los 50 productos disponibles en cada una de ellas.
#
# Si bien existen diferencias importantes en la cantidad de sucursales y
# observaciones disponibles por cadena, la composición de la canasta se
# mantiene constante.
#
# Esto permite realizar el análisis comparativo de precios sobre una base
# homogénea, evitando que las diferencias observadas respondan a productos
# faltantes o a cambios en la composición de la canasta.

tabla_cobertura_final <- cobertura_actualizada |>
  transmute(
    Cadena = comercio_bandera_nombre,
    Productos = productos_canasta,
    Sucursales = sucursales,
    Observaciones = observaciones,
    `Cobertura (%)` = cobertura_pct
  ) |>
  arrange(desc(Sucursales)) |>
  mutate(
    Productos = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Productos),
    
    Sucursales = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Sucursales),
    
    Observaciones = scales::label_number(
      big.mark = ".",
      decimal.mark = ",",
      accuracy = 1
    )(Observaciones),
    
    `Cobertura (%)` = paste0(
      scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 0.1
      )(`Cobertura (%)`),
      "%"
    )
  )

View(tabla_cobertura_final)

# A partir de esta validación, la canasta de 50 productos queda definida
# como base común para el análisis comparativo de precios entre cadenas.


# ------------------------------------------------------------
# LISTADO FINAL DE LOS 50 PRODUCTOS DE LA CANASTA
# ------------------------------------------------------------
# La canasta definitiva está compuesta por 50 productos únicos de consumo
# habitual, distribuidos en tres grandes categorías: alimentos y bebidas,
# limpieza y cuidado personal.
#
# La incorporación de la categoría permite visualizar de manera más clara
# la composición de la canasta utilizada para el análisis comparativo.

canasta_50_final <- canasta_50_actualizada |>
  mutate(
    Categoria = case_when(
      row_number() <= 35 ~ "Alimentos y bebidas",
      row_number() <= 42 ~ "Limpieza",
      TRUE ~ "Cuidado personal"
    ),
    `N°` = row_number()
  ) |>
  select(
    `N°`,
    Categoria,
    Producto = producto,
    `ID producto` = id_producto
  )

View(canasta_50_final)

# ------------------------------------------------------------
# COMPOSICIÓN DE LA CANASTA POR CATEGORÍA
# ------------------------------------------------------------
# La canasta se encuentra mayormente compuesta por alimentos y bebidas,
# que representan el 70% del total de productos seleccionados.
#
# Los productos de cuidado personal representan el 16% de la canasta,
# mientras que los artículos de limpieza explican el 14% restante.
#
# Esta composición refleja una mayor presencia de bienes de consumo
# frecuente, manteniendo al mismo tiempo representación de otras
# categorías habituales del gasto de los hogares.

resumen_categorias_canasta <- canasta_50_final |>
  count(Categoria, name = "Cantidad") |>
  mutate(
    `Participación (%)` = round(Cantidad / sum(Cantidad) * 100, 1)
  )

View(resumen_categorias_canasta)

# ------------------------------------------------------------
# GUARDAR CANASTA DEFINITIVA Y CADENAS SELECCIONADAS
# ------------------------------------------------------------

saveRDS(
  canasta_50_final,
  "input/canasta_50_final.rds"
)

saveRDS(
  cadenas_top14,
  "input/cadenas_top14.rds"
)

# ============================================================
# EXPORTACIÓN DE RESULTADOS
# ============================================================

# ------------------------------------------------------------
# 1. CREACIÓN DE CARPETAS DE EXPORTACIÓN
# ------------------------------------------------------------

ruta_tablas <- "output/tablas/tablas_descriptivas"

ruta_graficos <- "output/graficos/graficos_descriptivas"

dir.create(
  ruta_tablas,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  ruta_graficos,
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 2. EXPORTACIÓN DE TABLAS DESCRIPTIVAS
# ------------------------------------------------------------

# Resumen general de la base

write_csv(
  resumen_base,
  file.path(ruta_tablas, "resumen_base.csv")
)

# Estructura comercial por cadena

write_csv(
  resumen_cadenas,
  file.path(ruta_tablas, "resumen_cadenas.csv")
)

# Distribución porcentual de registros por cadena

write_csv(
  distribucion_cadenas,
  file.path(ruta_tablas, "distribucion_cadenas.csv")
)

# Estadísticas descriptivas de observaciones

write_csv(
  estadisticas_observaciones,
  file.path(ruta_tablas, "estadisticas_observaciones.csv")
)

# Estadísticas descriptivas de sucursales

write_csv(
  estadisticas_sucursales,
  file.path(ruta_tablas, "estadisticas_sucursales.csv")
)

# Estadísticas descriptivas de productos

write_csv(
  estadisticas_productos,
  file.path(ruta_tablas, "estadisticas_productos.csv")
)

# Top 10 productos con mayor cobertura

write_csv(
  tabla_top10_productos,
  file.path(ruta_tablas, "top10_productos_cobertura.csv")
)

# Distribución geográfica de sucursales

write_csv(
  resumen_localidades,
  file.path(ruta_tablas, "distribucion_localidades.csv")
)

# Estadísticas descriptivas y percentiles de precios

write_csv(
  tabla_resumen_precios,
  file.path(ruta_tablas, "resumen_precios.csv")
)


# ------------------------------------------------------------
# 3. EXPORTACIÓN DE TABLAS DE LA CANASTA
# ------------------------------------------------------------

# Cobertura de la canasta preseleccionada

write_csv(
  cobertura_canasta_cadenas,
  file.path(ruta_tablas, "cobertura_canasta_inicial.csv")
)

# Productos faltantes de la canasta inicial

write_csv(
  productos_faltantes_top14,
  file.path(ruta_tablas, "productos_faltantes_canasta_inicial.csv")
)

# Cobertura definitiva de la canasta

write_csv(
  cobertura_actualizada,
  file.path(ruta_tablas, "cobertura_canasta_definitiva.csv")
)

# Listado definitivo de 50 productos

write_csv(
  canasta_50_final,
  file.path(ruta_tablas, "canasta_50_final.csv")
)

# Composición de la canasta por categoría

write_csv(
  resumen_categorias_canasta,
  file.path(ruta_tablas, "composicion_canasta_categorias.csv")
)


# ------------------------------------------------------------
# 4. EXPORTACIÓN DE GRÁFICOS
# ------------------------------------------------------------

# Cantidad de sucursales por cadena

ggsave(
  file.path(ruta_graficos, "sucursales_por_cadena.png"),
  plot = grafico_sucursales,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

# Cantidad de productos distintos por cadena

ggsave(
  file.path(ruta_graficos, "productos_por_cadena.png"),
  plot = grafico_productos,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

# Dispersión de sucursales y productos

ggsave(
  file.path(ruta_graficos, "dispersion_sucursales_productos.png"),
  plot = grafico_dispersion,
  width = 10,
  height = 7,
  dpi = 300,
  bg = "white"
)

# Top 10 localidades por cantidad de sucursales

ggsave(
  file.path(ruta_graficos, "top10_localidades.png"),
  plot = grafico_localidades,
  width = 10,
  height = 7,
  dpi = 300,
  bg = "white"
)

# Histograma de distribución de precios

ggsave(
  file.path(ruta_graficos, "histograma_precios.png"),
  plot = grafico_histograma_precios,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

