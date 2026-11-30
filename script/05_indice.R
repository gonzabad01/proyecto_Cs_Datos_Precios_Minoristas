# ============================================================
# TP CIENCIA DE DATOS
# 05 - ÍNDICES DE COMPETITIVIDAD COMERCIAL
# ============================================================

# ============================================================
# 1. CARGAR BASE, CANASTA DEFINITIVA Y CADENAS DEL INDICE
# ============================================================

library(tidyverse)

# Base completa de Buenos Aires

buenos_aires <- readRDS(
  "input/buenos_aires.rds"
)

# Canasta definitiva de 50 productos

canasta_indice <- readRDS(
  "input/canasta_50_final.rds"
)

# 14 cadenas seleccionadas

cadenas_indice <- readRDS(
  "input/cadenas_top14.rds"
)

# ------------------------------------------------------------
# VALIDACIONES
# ------------------------------------------------------------

dim(buenos_aires)

nrow(canasta_indice)

n_distinct(
  canasta_indice$`ID producto`
)

length(cadenas_indice)

View(canasta_indice)
# ============================================================
# 2. CREAR BASE REDUCIDA CON LA CANASTA DEFINITIVA
# ============================================================

# Adaptamos los nombres de las variables de la canasta
# para utilizarlos en el análisis del índice.

canasta_indice <- canasta_indice |>
  transmute(
    numero = `N°`,
    categoria = Categoria,
    producto = Producto,
    id_producto = `ID producto`
  )


# Construimos la base utilizando únicamente los 50 productos
# de la canasta definitiva y las 14 cadenas seleccionadas.

base_candidatos <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_indice
  ) |>
  inner_join(
    canasta_indice,
    by = "id_producto"
  ) |>
  select(
    numero,
    categoria,
    producto,
    id_producto,
    productos_descripcion,
    productos_marca,
    productos_cantidad_presentacion,
    productos_unidad_medida_presentacion,
    productos_precio_lista,
    comercio_bandera_nombre,
    id_comercio,
    id_bandera,
    id_sucursal,
    sucursales_localidad
  )

# Validaciones
dim(base_candidatos)

n_distinct(base_candidatos$id_producto)

n_distinct(base_candidatos$comercio_bandera_nombre)

View(base_candidatos)

# ------------------------------------------------------------
# 2.1 CONTROL DE UNICIDAD PRODUCTO-SUCURSAL
# ------------------------------------------------------------

# Verificamos que cada producto tenga una única observación
# dentro de cada sucursal en el día analizado.

control_producto_sucursal <- base_candidatos |>
  count(
    comercio_bandera_nombre,
    id_comercio,
    id_bandera,
    id_sucursal,
    id_producto,
    name = "registros"
  )

# Cantidad de combinaciones producto-sucursal repetidas
sum(control_producto_sucursal$registros > 1)

# Resultado: 0 casos repetidos.
#
# Por lo tanto, cada combinación producto-sucursal aparece una sola vez
# en la base y ninguna sucursal recibe un peso adicional por disponer
# de múltiples registros del mismo producto.
#
# Esto permite calcular directamente la mediana de precios por
# producto y cadena utilizando las observaciones disponibles.


# ============================================================
# 3. CONTROL DE CONSISTENCIA DE LOS 50 PRODUCTOS
# ============================================================

# Verificamos la cobertura y consistencia de cada producto
# dentro de las 14 cadenas seleccionadas.

control_productos <- base_candidatos |>
  group_by(
    numero,
    categoria,
    producto,
    id_producto
  ) |>
  summarise(
    observaciones = n(),
    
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
    
    descripciones = n_distinct(
      productos_descripcion
    ),
    
    cantidades_distintas = n_distinct(
      productos_cantidad_presentacion
    ),
    
    unidades_distintas = n_distinct(
      productos_unidad_medida_presentacion
    ),
    
    precio_minimo = min(
      productos_precio_lista,
      na.rm = TRUE
    ),
    
    precio_mediano = median(
      productos_precio_lista,
      na.rm = TRUE
    ),
    
    precio_maximo = max(
      productos_precio_lista,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  arrange(numero)

View(control_productos)

# Verifica que la tabla de control contenga exactamente los 50 productos de la canasta.
table(control_productos$cadenas)
# Verifica que los 50 productos estén presentes en las 14 cadenas seleccionadas.
nrow(control_productos)
# Verifica que no exista ningún producto con cobertura inferior a las 14 cadenas.
control_productos |>
  filter(
    cadenas != 14
  )
# ============================================================
# 4. PRECIO MEDIANO POR PRODUCTO Y CADENA
# ============================================================

# Calculamos el precio mediano de cada producto dentro de cada cadena.
# La mediana reduce la influencia de valores extremos entre sucursales.

precios_cadena_producto <- base_candidatos |>
  group_by(
    numero,
    categoria,
    producto,
    id_producto,
    comercio_bandera_nombre
  ) |>
  summarise(
    observaciones = n(),
    
    sucursales = n_distinct(
      paste(
        id_comercio,
        id_bandera,
        id_sucursal
      )
    ),
    
    precio_mediano_cadena = median(
      productos_precio_lista,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  arrange(
    numero,
    comercio_bandera_nombre
  )

View(precios_cadena_producto)

# Verifica que existan las 700 combinaciones esperadas:
# 50 productos × 14 cadenas.
nrow(precios_cadena_producto)

# Verifica que cada producto esté representado en las 14 cadenas.
table(
  precios_cadena_producto |>
    count(id_producto) |>
    pull(n)
)

# Verifica que no falte ninguna combinación producto-cadena.
precios_cadena_producto |>
  count(id_producto) |>
  filter(n != 14)

# Confirmamos que la base esta completamente balanceada. 
# Se obtienen las 700 combinaciones esperadas entre 50 productos y 14 cadenas.
# Cada uno de los 50 productos aparece en las 14 cadenas seleccionadas.
# No existen combinaciones faltantes producto-cadena dentro de la base del índice.


# ============================================================
# 5. COBERTURA DE PRODUCTOS POR CADENA
# ============================================================

# Verificamos que cada cadena contenga los 50 productos
# definidos en la canasta del índice.

cobertura_cadenas <- precios_cadena_producto |>
  group_by(
    comercio_bandera_nombre
  ) |>
  summarise(
    productos_disponibles = n_distinct(id_producto),
    .groups = "drop"
  ) |>
  arrange(
    comercio_bandera_nombre
  )

View(cobertura_cadenas)

# Validación
unique(cobertura_cadenas$productos_disponibles)

# ============================================================
# 6. MATRIZ DE COBERTURA PRODUCTO × CADENA
# ============================================================

# Construimos una matriz de presencia para verificar visualmente
# que los 50 productos estén disponibles en las 14 cadenas.

matriz_cobertura <- precios_cadena_producto |>
  mutate(
    disponible = 1
  ) |>
  select(
    comercio_bandera_nombre,
    producto,
    disponible
  ) |>
  pivot_wider(
    names_from = producto,
    values_from = disponible,
    values_fill = 0
  ) |>
  arrange(
    comercio_bandera_nombre
  )

View(matriz_cobertura)

# Validación del tamaño de la matriz
dim(matriz_cobertura)

# Verifica que no exista ningún producto faltante
# en ninguna de las 14 cadenas.

sum(
  matriz_cobertura |>
    select(-comercio_bandera_nombre) == 0
)

# No existe ningún producto faltante en ninguna de las 14 cadenas.
# La matriz confirma cobertura completa para los 50 productos seleccionados.

# ============================================================
# 7. CANTIDAD DE CADENAS QUE TIENEN CADA PRODUCTO
# ============================================================

# Verificamos cuántas cadenas contienen cada uno de los
# 50 productos de la canasta definitiva.

cobertura_productos <- precios_cadena_producto |>
  group_by(
    numero,
    categoria,
    producto,
    id_producto
  ) |>
  summarise(
    cadenas_disponibles = n_distinct(
      comercio_bandera_nombre
    ),
    .groups = "drop"
  ) |>
  arrange(numero)

View(cobertura_productos)

# Verifica que todos los productos estén presentes en las 14 cadenas.
table(cobertura_productos$cadenas_disponibles)

# Verifica que no exista ningún producto con cobertura incompleta.
cobertura_productos |>
  filter(cadenas_disponibles != 14)


# ============================================================
# 8. CALCULAR PRECIO DE REFERENCIA POR PRODUCTO
# ============================================================

# Para cada producto se calcula un precio de referencia tomando
# la mediana de los precios representativos de las 14 cadenas.
#
# Previamente, el precio representativo de cada cadena se obtiene
# mediante la mediana de sus observaciones para ese producto.

precios_cadena_producto <- precios_cadena_producto |>
  group_by(
    producto,
    id_producto
  ) |>
  mutate(
    precio_referencia = median(
      precio_mediano_cadena,
      na.rm = TRUE
    )
  ) |>
  ungroup()

View(
  precios_cadena_producto |>
    select(
      numero,
      categoria,
      producto,
      comercio_bandera_nombre,
      precio_mediano_cadena,
      precio_referencia
    ) |>
    mutate(
      across(
        c(precio_mediano_cadena, precio_referencia),
        scales::label_currency(
          prefix = "$ ",
          big.mark = ".",
          decimal.mark = ",",
          accuracy = 0.01
        )
      )
    )
)

# El precio de referencia representa un valor central común para cada producto,
# calculado a partir de los precios medianos de las 14 cadenas.
# Este valor se utilizará como base 100 para comparar cuánto se encuentra
# cada cadena por encima o por debajo del nivel de referencia.


# ============================================================
# 9. INDICE RELATIVO POR PRODUCTO Y CADENA
# ============================================================

# Calculamos cuánto representa el precio de cada cadena
# respecto del precio de referencia de ese mismo producto.
#
# Un índice igual a 100 indica que el precio coincide con la referencia.
# Un índice menor a 100 indica un precio inferior a la referencia.
# Un índice mayor a 100 indica un precio superior a la referencia.

precios_cadena_producto <- precios_cadena_producto |>
  mutate(
    indice_producto = (
      precio_mediano_cadena /
        precio_referencia
    ) * 100
  )

# ------------------------------------------------------------
# TABLA PARA ACOMPAÑAR INTERPRETACIÓN
# ------------------------------------------------------------
View(
  precios_cadena_producto |>
    select(
      numero,
      categoria,
      producto,
      comercio_bandera_nombre,
      precio_mediano_cadena,
      precio_referencia,
      indice_producto
    ) |>
    arrange(
      numero,
      indice_producto
    ) |>
    mutate(
      across(
        c(precio_mediano_cadena, precio_referencia),
        scales::label_currency(
          prefix = "$ ",
          big.mark = ".",
          decimal.mark = ",",
          accuracy = 0.01
        )
      ),
      indice_producto = round(indice_producto, 2)
    )
)

# Interpretación del índice:
#
# El índice toma como base 100 el precio de referencia de cada producto.
#
# - Índice = 100: el precio de la cadena coincide con el valor de referencia.
# - Índice < 100: el precio de la cadena está por debajo del valor de referencia.
# - Índice > 100: el precio de la cadena está por encima del valor de referencia.
#
# Por ejemplo:
# - Índice = 90  -> el precio está 10% por debajo de la referencia.
# - Índice = 112 -> el precio está 12% por encima de la referencia.


# ============================================================
# 10. ANALISIS DE LA DISTRIBUCION DEL INDICE RELATIVO
# ============================================================

# Analizamos la distribución general de los 700 índices relativos
# correspondientes a los 50 productos en las 14 cadenas.

summary(
  precios_cadena_producto$indice_producto
)

sd(
  precios_cadena_producto$indice_producto,
  na.rm = TRUE
)
# La distribución de los índices relativos se concentra alrededor de 100.
# La mediana es exactamente 100 y la media es 99,76, lo que indica que,
# en términos generales, los precios de las cadenas se encuentran próximos
# al precio de referencia de cada producto.
#
# El 50% central de los índices se encuentra entre 97,56 y 103,
# mostrando una dispersión relativamente baja para la mayoría de los casos.
#
# Sin embargo, existen diferencias puntuales más importantes:
# el índice mínimo es 58,26 (41,74% por debajo de la referencia)
# y el máximo es 125,26 (25,26% por encima).
#
# El desvío estándar de 7,25 indica una variabilidad moderada de los
# precios relativos entre cadenas.



# ------------------------------------------------------------
# Analizamos la variación del índice entre cadenas para cada producto.
# ------------------------------------------------------------

# La tabla permite observar cuánto varía el precio relativo de cada producto
# entre las 14 cadenas.
#
# Valores centrales cercanos a 100 indican que los precios de las cadenas
# se concentran alrededor del precio de referencia.
#
# Una mayor distancia entre el mínimo y el máximo, junto con un mayor
# desvío estándar, indica mayores diferencias de precios entre cadenas
# para ese producto.

distribucion_indice_producto <- precios_cadena_producto |>
  group_by(
    numero,
    categoria,
    producto
  ) |>
  summarise(
    minimo = min(indice_producto),
    q1 = quantile(indice_producto, 0.25),
    mediana = median(indice_producto),
    media = mean(indice_producto),
    q3 = quantile(indice_producto, 0.75),
    maximo = max(indice_producto),
    desvio = sd(indice_producto),
    .groups = "drop"
  ) |>
  arrange(numero)

View(
  distribucion_indice_producto |>
    mutate(
      across(
        c(minimo, q1, mediana, media, q3, maximo, desvio),
        ~ round(.x, 2)
      )
    )
)

# Algunos productos presentan diferencias importantes entre cadenas.
# Los mayores desvíos se observan en el Café Dolca, el Arroz Ala,
# el Nesquik, la Yerba Amanda y la Harina Favorita, indicando que
# para estos productos la elección de la cadena tiene mayor incidencia
# sobre el precio pagado.
#
# El Café Dolca presenta el mayor desvío estándar (14,84), seguido por
# el Arroz Ala (14,29). También se destacan Nesquik (11,87),
# Yerba Amanda (11,39) y Harina Favorita (10,63).
#
# El valor mínimo más extremo corresponde al Nesquik, con un índice
# de 58,26, es decir, un precio 41,74% inferior a su referencia.
#
# En el extremo superior, la Lavandina Ayudín alcanza un índice de
# 125,26, equivalente a un precio 25,26% superior a su referencia.
#
# En contraste, productos como la Mayonesa Natura presentan precios
# mucho más homogéneos entre cadenas, con un desvío de apenas 1,25.
#
# En síntesis, si bien la mayoría de los productos presenta diferencias
# moderadas de precios entre cadenas, existen productos específicos
# donde la dispersión es considerablemente mayor.


# ------------------------------------------------------------
# GRÁFICO DE DISTRIBUCIÓN DEL ÍNDICE RELATIVO
# ------------------------------------------------------------
# El gráfico permite observar cómo se distribuyen los 700 índices relativos
# alrededor del valor de referencia 100.
#
# La distribución presenta una fuerte concentración alrededor del índice 100,
# lo que indica que la mayoría de los precios observados se encuentran próximos
# al precio de referencia de cada producto.
#
# La mayor parte de las observaciones se concentra aproximadamente entre
# índices de 95 y 105.
#
# Los valores ubicados hacia la izquierda de 100 representan precios inferiores
# a la referencia, mientras que los valores hacia la derecha representan
# precios superiores.
#
# En conjunto, el gráfico confirma una dispersión general moderada,
# con pocos casos extremos, es decir diferencias de precios más importantes. 

grafico_distribucion_indice <- ggplot(
  precios_cadena_producto,
  aes(x = indice_producto)
) +
  geom_histogram(
    binwidth = 2
  ) +
  geom_vline(
    xintercept = 100,
    linetype = "dashed"
  ) +
  labs(
    title = "Distribución de los índices relativos de precios",
    subtitle = "Base 100 = precio de referencia de cada producto",
    x = "Índice relativo",
    y = "Cantidad de observaciones"
  ) +
  theme_minimal()

print(grafico_distribucion_indice)

# ============================================================
# 11. INDICE DE PRECIOS RELATIVOS POR CADENA
# ============================================================

# Los índices de cada producto ya están expresados en base 100.
#
# Como las 14 cadenas poseen exactamente los mismos 50 productos,
# cada producto recibe la misma ponderación dentro del índice.
#
# Cada producto representa implícitamente 1/50 del índice, es decir, un 2%.
#
# Se utiliza la media geométrica porque estamos agregando
# índices relativos de precios.

indice_precios_relativos <- precios_cadena_producto |>
  group_by(
    comercio_bandera_nombre
  ) |>
  summarise(
    productos = n_distinct(id_producto),
    
    indice_precios_relativos = exp(
      mean(
        log(indice_producto),
        na.rm = TRUE
      )
    ),
    
    .groups = "drop"
  ) |>
  arrange(indice_precios_relativos)

# Interpretación:
#
# El índice resume el nivel relativo de precios de cada cadena
# considerando los mismos 50 productos.
#
# - Índice = 100: la cadena se ubica en el nivel de referencia.
# - Índice < 100: la cadena presenta, en términos relativos,
#   precios inferiores al nivel de referencia.
# - Índice > 100: la cadena presenta, en términos relativos,
#   precios superiores al nivel de referencia.
#
# Por ejemplo:
# - Índice = 95  -> nivel de precios aproximadamente 5% inferior.
# - Índice = 107 -> nivel de precios aproximadamente 7% superior.

View(
  indice_precios_relativos |>
    mutate(
      indice_precios_relativos = round(
        indice_precios_relativos,
        2
      )
    )
)


# Maxi presenta el menor índice, con un valor de 85,1, lo que indica un nivel
# de precios aproximadamente 14,9% inferior al valor de referencia.
#
# La mayoría de las cadenas se concentra alrededor del índice 100, lo que
# indica diferencias relativamente moderadas en sus niveles generales de precios.
#
# Vea, SuperChangomas, Supermercados DIA, Market, Changomas,
# Hipermercado Carrefour e HiperChangomas se ubican ligeramente por debajo
# del valor de referencia.
#
# En cambio, Cooperativa Obrera, COTO, Express, Disco, Jumbo y La Anónima
# presentan índices superiores a 100, indicando niveles de precios
# relativamente más elevados.
#
# Jumbo y La Anónima se encuentran entre las cadenas con mayores niveles
# relativos de precios dentro del conjunto analizado.


# Verifica que se haya calculado un índice para cada una de las 14 cadenas.
nrow(indice_precios_relativos)
# Verifica que todas las cadenas hayan sido evaluadas con los 50 productos.
table(indice_precios_relativos$productos)

# ============================================================
# 12. REVISAR COMPONENTES DEL INDICE POR CADENA
# ============================================================

# Se desagrega el índice general para analizar cómo se posiciona
# cada producto dentro de cada cadena respecto de su precio de referencia.

detalle_indice <- precios_cadena_producto |>
  select(
    numero,
    categoria,
    comercio_bandera_nombre,
    producto,
    precio_mediano_cadena,
    precio_referencia,
    indice_producto
  ) |>
  arrange(
    comercio_bandera_nombre,
    indice_producto
  )

View(
  detalle_indice |>
    mutate(
      across(
        c(precio_mediano_cadena, precio_referencia),
        scales::label_currency(
          prefix = "$ ",
          big.mark = ".",
          decimal.mark = ",",
          accuracy = 0.01
        )
      ),
      indice_producto = round(indice_producto, 2)
    )
)

# Analizamos específicamente Maxi por ser la cadena
# con el menor índice de precios relativos.

detalle_maxi <- detalle_indice |>
  filter(
    comercio_bandera_nombre == "Maxi"
  ) |>
  arrange(indice_producto)

View(
  detalle_maxi |>
    mutate(
      across(
        c(precio_mediano_cadena, precio_referencia),
        scales::label_currency(
          prefix = "$ ",
          big.mark = ".",
          decimal.mark = ",",
          accuracy = 0.01
        )
      ),
      indice_producto = round(indice_producto, 2)
    )
)

# Cuenta cuántos productos de Maxi están por debajo, iguales
# o por encima del precio de referencia.

detalle_maxi |>
  summarise(
    debajo_100 = sum(indice_producto < 100),
    igual_100 = sum(indice_producto == 100),
    encima_100 = sum(indice_producto > 100)
  )
# En Maxi, 49 de los 50 productos analizados presentan un índice inferior a 100
# y solamente 1 producto se encuentra por encima del precio de referencia.
#
# Esto confirma que el bajo índice general de Maxi (85,1) no está explicado
# por unos pocos productos extremos, sino por un nivel de precios
# consistentemente inferior en prácticamente toda la canasta.

# Identificamos el único producto de Maxi con precio superior a la referencia.

detalle_maxi |>
  filter(indice_producto > 100) |>
  select(
    categoria,
    producto,
    precio_mediano_cadena,
    precio_referencia,
    indice_producto
  )

# El único producto de Maxi con un precio superior al valor de referencia
# es la Leche chocolatada Cindor 1 L, con un índice aproximado de 107,67,
# equivalente a un precio 7,7% superior a la referencia.
#
# Por lo tanto, el comportamiento de Maxi continúa siendo claramente
# consistente: 49 de los 50 productos presentan precios relativos inferiores
# al valor de referencia.


# ============================================================
# 13. CONTROL: MEDIA GEOMETRICA VS ARITMETICA
# ============================================================

# Comparamos el índice calculado mediante media geométrica
# con el que resultaría utilizando una media aritmética.
#
# La media geométrica se mantiene como método principal porque
# estamos agregando índices relativos de precios.
#
# Esta comparación permite verificar si la elección del método
# modifica de manera importante el resultado de cada cadena.

comparacion_indices <- precios_cadena_producto |>
  group_by(
    comercio_bandera_nombre
  ) |>
  summarise(
    indice_geometrico = exp(
      mean(
        log(indice_producto),
        na.rm = TRUE
      )
    ),
    
    indice_aritmetico = mean(
      indice_producto,
      na.rm = TRUE
    ),
    
    diferencia = indice_aritmetico -
      indice_geometrico,
    
    .groups = "drop"
  ) |>
  arrange(indice_geometrico)

View(
  comparacion_indices |>
    mutate(
      across(
        c(indice_geometrico, indice_aritmetico, diferencia),
        ~ round(.x, 2)
      )
    )
)

# La comparación entre la media geométrica y la media aritmética muestra
# diferencias muy reducidas en las 14 cadenas analizadas.
#
# En la mayoría de los casos, la diferencia entre ambos métodos es inferior
# a 0,30 puntos de índice.
#
# La mayor diferencia se observa en Maxi, con 0,64 puntos, aunque este valor
# continúa siendo pequeño en relación con el nivel general del índice.
#
# El orden relativo de las cadenas se mantiene prácticamente sin cambios,
# por lo que las conclusiones sobre sus niveles relativos de precios son
# robustas frente al método de agregación utilizado.
#
# Se mantiene la media geométrica como metodología principal por tratarse
# de la agregación de índices relativos de precios.


# ============================================================
# 14. CONTROL DE REPRESENTATIVIDAD POR SUCURSALES
# ============================================================

# Verificamos cuántas sucursales y observaciones respaldan
# el precio mediano de cada combinación producto-cadena.

control_cobertura <- precios_cadena_producto |>
  select(
    numero,
    categoria,
    comercio_bandera_nombre,
    producto,
    observaciones,
    sucursales,
    precio_mediano_cadena
  ) |>
  arrange(
    comercio_bandera_nombre,
    numero
  )

View(
  control_cobertura |>
    mutate(
      precio_mediano_cadena = scales::label_currency(
        prefix = "$ ",
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 0.01
      )(precio_mediano_cadena)
    )
)

# ============================================================
# 15. RESUMEN DE REPRESENTATIVIDAD POR CADENA
# ============================================================

# Resumimos cuántas sucursales respaldan, en términos mínimos,
# medianos y máximos, los precios utilizados para cada cadena.

resumen_cobertura_cadenas <- control_cobertura |>
  group_by(
    comercio_bandera_nombre
  ) |>
  summarise(
    productos = n_distinct(producto),
    
    sucursales_minimas = min(
      sucursales
    ),
    
    sucursales_mediana = median(
      sucursales
    ),
    
    sucursales_maximas = max(
      sucursales
    ),
    
    observaciones_totales = sum(
      observaciones
    ),
    
    .groups = "drop"
  ) |>
  arrange(
    sucursales_mediana
  )

View(resumen_cobertura_cadenas)

# Las 14 cadenas mantienen los 50 productos de la canasta, pero presentan
# diferencias importantes en la cantidad de sucursales que respaldan
# los precios utilizados para construir el índice.
#
# Supermercados DIA presenta la mayor cobertura, con 423 sucursales
# para los productos analizados.
#
# También presentan una cobertura elevada Cooperativa Obrera y Express,
# con medianas de 91 y 73 sucursales respectivamente.
#
# En el otro extremo, SuperChangomas presenta una cobertura uniforme
# de 7 sucursales y Changomas de 12 sucursales para los 50 productos.
#
# Algunas cadenas presentan una cobertura mediana elevada pero cuentan
# con productos puntuales relevados en muy pocas sucursales.
# Por ejemplo, La Anónima y Express alcanzan un mínimo de 1 sucursal,
# mientras que Jumbo, Vea y Cooperativa Obrera presentan mínimos de 2.
#
# En general, la representatividad es suficiente para realizar la comparación,
# aunque resulta conveniente identificar las combinaciones producto-cadena
# con muy pocas sucursales para evaluar posibles casos particulares.

# ============================================================
# 16. DETECTAR PRODUCTOS CON BAJA REPRESENTATIVIDAD
# ============================================================

# Identificamos las combinaciones producto-cadena cuyo precio mediano
# se construyó utilizando información de 3 sucursales o menos.

cobertura_baja <- control_cobertura |>
  filter(
    sucursales <= 3
  ) |>
  arrange(
    sucursales,
    comercio_bandera_nombre,
    numero
  )

View(
  cobertura_baja |>
    mutate(
      precio_mediano_cadena = scales::label_currency(
        prefix = "$ ",
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 0.01
      )(precio_mediano_cadena)
    )
)

# Cantidad de combinaciones producto-cadena con 3 sucursales o menos.
nrow(cobertura_baja)

# De las 700 combinaciones producto-cadena que componen el índice,
# solamente 10 presentan información proveniente de 3 sucursales o menos.
#
# Dentro de estos casos, 3 combinaciones se encuentran respaldadas por
# una única sucursal, 5 por dos sucursales y 2 por tres sucursales.
#
# Estos casos se distribuyen entre distintas cadenas y productos, por lo
# que no se observa un problema generalizado de baja representatividad
# asociado a una cadena específica.
#
# Dado que representan una proporción reducida del total, se mantienen
# dentro del índice para conservar la canasta balanceada de 50 productos
# en las 14 cadenas, aunque se identifican como casos de menor respaldo
# muestral.

# ============================================================
# 17. TABLA FINAL DEL INDICE DE PRECIOS RELATIVOS
# ============================================================

# Calculamos la diferencia de cada cadena respecto del valor de referencia 100.

resultado_indice <- indice_precios_relativos |>
  mutate(
    diferencia_referencia = indice_precios_relativos - 100
  ) |>
  arrange(
    indice_precios_relativos
  )

View(
  resultado_indice |>
    mutate(
      indice_precios_relativos = round(
        indice_precios_relativos,
        2
      ),
      diferencia_referencia = round(
        diferencia_referencia,
        2
      )
    )
)

# La diferencia respecto de 100 expresa directamente cuánto se aleja
# el nivel relativo de precios de cada cadena del valor de referencia.
#
# - Diferencia negativa: la cadena presenta precios relativamente inferiores.
# - Diferencia igual a 0: la cadena coincide con el nivel de referencia.
# - Diferencia positiva: la cadena presenta precios relativamente superiores.
#
# Por ejemplo, Maxi presenta un índice de 85,10 y una diferencia de -14,90,
# indicando un nivel relativo de precios aproximadamente 14,9% inferior
# al valor de referencia.


# ============================================================
# 18. GRAFICO DEL INDICE DE PRECIOS RELATIVOS POR CADENA
# ============================================================
# Lectura del gráfico:
#
# - Barras por debajo de 100: cadenas con precios relativamente inferiores.
# - Barras por encima de 100: cadenas con precios relativamente superiores.
# - Cuanto mayor es la distancia respecto de 100, mayor es la diferencia
#   del nivel general de precios respecto de la referencia.

resultado_indice_grafico <- resultado_indice |>
  mutate(
    comercio_bandera_nombre = recode(
      comercio_bandera_nombre,
      "Cooperativa Obrera Limitada de Consumo y Vivienda" = "Coop. Obrera"
    )
  )

grafico_indice_precios <- ggplot(
  resultado_indice_grafico,
  aes(
    x = reorder(
      comercio_bandera_nombre,
      indice_precios_relativos
    ),
    y = indice_precios_relativos
  )
) +
  geom_col(
    width = 0.7
  ) +
  geom_hline(
    yintercept = 100,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_text(
    aes(
      y = ifelse(
        indice_precios_relativos >= 97 &
          indice_precios_relativos <= 102,
        103,
        indice_precios_relativos + 0.8
      ),
      label = round(indice_precios_relativos, 1)
    ),
    hjust = 0,
    size = 4
  ) +
  coord_flip() +
  labs(
    title = "Índice de precios relativos por cadena",
    subtitle = "Canasta común de 50 productos | Base 100 = precio de referencia",
    x = NULL,
    y = "Índice relativo"
  ) +
  expand_limits(
    y = max(resultado_indice$indice_precios_relativos) + 5
  ) +
  theme_minimal()

print(grafico_indice_precios)

# ============================================================
# 19. GRAFICO - DIFERENCIA RESPECTO DE BASE 100
# ============================================================

# El gráfico muestra de forma directa cuántos puntos porcentuales se encuentra
# cada cadena por encima o por debajo del nivel de referencia..
#
# Maxi se destaca claramente como la cadena con menor nivel relativo
# de precios, ubicándose aproximadamente 14,9% por debajo de la referencia.
#
# El resto de las cadenas presenta diferencias considerablemente menores.
# Vea, SuperChangomas, Supermercados DIA, Market, Changomas,
# Hipermercado Carrefour e HiperChangomas se ubican entre 0,7% y 2,4%
# por debajo del nivel de referencia.
#
# Por encima de la referencia se encuentran Coop. Obrera, COTO, Express,
# Disco, Jumbo y La Anónima.
#
# La Anónima presenta el mayor nivel relativo de precios, con una diferencia
# de 5,7% por encima de la referencia, seguida por Jumbo y Disco,
# con aproximadamente 4,6% y 4,5% respectivamente.
#
# En términos generales, salvo el caso de Maxi, las diferencias entre
# cadenas se mantienen relativamente próximas al nivel de referencia.

grafico_diferencia_precios <- ggplot(
  resultado_indice_grafico,
  aes(
    x = reorder(
      comercio_bandera_nombre,
      diferencia_referencia
    ),
    y = diferencia_referencia
  )
) +
  geom_col(
    width = 0.7
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_text(
    aes(
      label = paste0(
        ifelse(diferencia_referencia > 0, "+", ""),
        round(diferencia_referencia, 1),
        "%"
      )
    ),
    hjust = ifelse(
      resultado_indice_grafico$diferencia_referencia >= 0,
      -0.15,
      1.15
    ),
    size = 4
  ) +
  coord_flip(
    clip = "off"
  ) +
  scale_y_continuous(
    limits = c(-17, 8),
    breaks = seq(-15, 5, 5)
  ) +
  labs(
    title = "Diferencia de precios respecto del nivel de referencia",
    subtitle = "Canasta común de 50 productos | Base 100 = nivel de referencia",
    x = NULL,
    y = "Diferencia respecto de la referencia (%)"
  ) +
  theme_minimal() +
  theme(
    plot.margin = margin(
      10,
      40,
      10,
      40
    )
  )

print(grafico_diferencia_precios)

# ============================================================
# 20. PREPARAR BASE PARA HEATMAP POR CATEGORIA
# ============================================================

# Calculamos un índice relativo para cada categoría dentro de cada cadena.
# Se utiliza la media geométrica de los índices de los productos
# pertenecientes a cada categoría.

base_heatmap <- precios_cadena_producto |>
  group_by(
    comercio_bandera_nombre,
    categoria
  ) |>
  summarise(
    productos = n_distinct(id_producto),
    
    indice_categoria = exp(
      mean(
        log(indice_producto),
        na.rm = TRUE
      )
    ),
    
    .groups = "drop"
  ) |>
  left_join(
    indice_precios_relativos |>
      select(
        comercio_bandera_nombre,
        indice_precios_relativos
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cadena_grafico = recode(
      comercio_bandera_nombre,
      "Cooperativa Obrera Limitada de Consumo y Vivienda" = "Coop. Obrera"
    )
  )

View(
  base_heatmap |>
    mutate(
      indice_categoria = round(indice_categoria, 2),
      indice_precios_relativos = round(indice_precios_relativos, 2)
    )
)

# Verificamos que exita la combinación de 14 cadenas x 3 categorías. 
nrow(base_heatmap)

# ============================================================
# 21. HEATMAP DEL INDICE RELATIVO POR CATEGORIA Y CADENA
# ============================================================

## El heatmap permite comparar visualmente el nivel relativo de precios
# de cada categoría dentro de cada cadena.
#
# La escala de colores se encuentra centrada en el índice 100:
#
# - Tonos azules: índices inferiores a 100, indicando precios
#   relativamente más bajos que el nivel de referencia.
#
# - Color blanco: valores próximos a 100, indicando precios
#   cercanos al nivel de referencia.
#
# - Tonos salmón: índices superiores a 100, indicando precios
#   relativamente más altos que el nivel de referencia.
#
# Cuanto mayor sea la intensidad del azul o del salmón, mayor será
# la distancia del índice respecto del valor de referencia 100.
#
# El valor numérico dentro de cada celda permite conocer el índice
# exacto de cada categoría para cada cadena.

grafico_heatmap <- ggplot(
  base_heatmap,
  aes(
    x = categoria,
    y = reorder(
      cadena_grafico,
      indice_precios_relativos
    ),
    fill = indice_categoria
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.8
  ) +
  geom_text(
    aes(
      label = round(indice_categoria, 1)
    ),
    size = 4
  ) +
  scale_fill_gradient2(
    midpoint = 100,
    low = "lightblue",
    mid = "white",
    high = "salmon"
  ) +
  labs(
    title = "Índice relativo de precios por categoría y cadena",
    subtitle = "Base 100 = precio de referencia de cada categoría",
    x = NULL,
    y = NULL,
    fill = "Índice"
  ) +
  theme_minimal(
    base_size = 13
  ) +
  theme(
    axis.text.x = element_text(
      size = 11
    ),
    axis.text.y = element_text(
      size = 10
    ),
    panel.grid = element_blank()
  )

grafico_heatmap

# ============================================================
# 22. INDICE COMPUESTO DE COMPETITIVIDAD COMERCIAL
# Precio + Surtido + Presencia
# ============================================================

# ------------------------------------------------------------
# 22.1 DIMENSIONES DE SURTIDO Y PRESENCIA
# ------------------------------------------------------------

# Para construir el índice compuesto incorporamos dos dimensiones
# adicionales al precio:
#
# - Surtido: cantidad total de productos distintos observados en
#   el conjunto de sucursales relevadas de cada cadena.
#
# - Presencia: cantidad total de sucursales relevadas de cada cadena.
#
# Estas dimensiones se calculan sobre la base completa y no solamente
# sobre los 50 productos de la canasta, porque buscan representar
# características generales de la estructura comercial observada
# de cada cadena.

dimensiones_cadena <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_indice
  ) |>
  group_by(
    comercio_bandera_nombre
  ) |>
  summarise(
    
    # Amplitud total del surtido observado de la cadena
    surtido = n_distinct(id_producto),
    
    # Presencia comercial observada de la cadena
    sucursales = n_distinct(
      paste(
        id_comercio,
        id_bandera,
        id_sucursal
      )
    ),
    
    .groups = "drop"
  ) |>
  arrange(
    desc(surtido)
  )

View(
  dimensiones_cadena |>
    mutate(
      surtido = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 1
      )(surtido)
    )
)

# Las cadenas presentan diferencias importantes tanto en la amplitud
# del surtido observado como en su presencia dentro de la base.
#
# Hipermercado Carrefour presenta la mayor cantidad de productos
# distintos observados, con 33.762, seguido por SuperChangomas,
# HiperChangomas y Changomas.
#
# En cambio, Supermercados DIA presenta el menor surtido observado
# del conjunto, con 4.372 productos, pero posee ampliamente la mayor
# cantidad de sucursales relevadas, con 423 establecimientos.
#
# También se observan casos como Express, que combina un surtido
# relativamente reducido con una presencia elevada.
#
# Esto sugiere que Surtido y Presencia captan dimensiones diferentes
# de la estructura comercial de las cadenas y no necesariamente
# evolucionan en el mismo sentido.


# ------------------------------------------------------------
# 22.1.1 CONTROL DE ROBUSTEZ DE LA MEDIDA DE SURTIDO
# ------------------------------------------------------------

# Como control, comparamos el surtido total observado de cada
# cadena con el surtido mediano observado en una sucursal típica.
#
# El objetivo es verificar que la amplitud total de surtido mantenga
# una relación consistente con la variedad observada a nivel de sucursal
# y no responda únicamente a la cantidad de sucursales relevadas.

surtido_mediano_sucursal <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_indice
  ) |>
  group_by(
    comercio_bandera_nombre,
    id_comercio,
    id_bandera,
    id_sucursal
  ) |>
  summarise(
    productos_sucursal = n_distinct(id_producto),
    .groups = "drop"
  ) |>
  group_by(
    comercio_bandera_nombre
  ) |>
  summarise(
    surtido_mediano = median(productos_sucursal),
    .groups = "drop"
  )

control_surtido <- dimensiones_cadena |>
  select(
    comercio_bandera_nombre,
    surtido_total = surtido
  ) |>
  left_join(
    surtido_mediano_sucursal,
    by = "comercio_bandera_nombre"
  )

View(
  control_surtido |>
    arrange(
      desc(surtido_total)
    )
)

spearman_surtido <- cor(
  control_surtido$surtido_total,
  control_surtido$surtido_mediano,
  method = "spearman"
)

round(
  spearman_surtido,
  3
)

# La correlación de Spearman entre el surtido total observado
# y el surtido mediano por sucursal es de 0,885.
#
# Este valor indica una asociación alta entre ambas medidas.
#
# En términos generales, las cadenas con mayor amplitud total
# de surtido también tienden a presentar una mayor variedad
# de productos dentro de una sucursal típica.
#
# Este resultado indica que la medida de surtido total mantiene
# una relación consistente con el nivel de variedad observado
# a nivel de sucursal.
#
# Por lo tanto, se mantiene el surtido total observado como
# medida de amplitud comercial dentro del índice compuesto.


# ------------------------------------------------------------
# 22.1.2 CONTROL DE COBERTURA DE LAS SUCURSALES
# ------------------------------------------------------------

# Como control adicional, evaluamos si existen sucursales con una
# cantidad de productos observados marcadamente inferior a la
# cobertura habitual de su propia cadena.
#
# Para evitar utilizar un umbral absoluto, se considera de cobertura
# muy baja a una sucursal cuyo número de productos observados sea
# inferior al 25% de la mediana de su cadena.

control_cobertura_sucursal <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_indice
  ) |>
  group_by(
    comercio_bandera_nombre,
    id_comercio,
    id_bandera,
    id_sucursal
  ) |>
  summarise(
    productos_sucursal = n_distinct(id_producto),
    .groups = "drop"
  )

resumen_sucursales_muy_bajas <- control_cobertura_sucursal |>
  group_by(
    comercio_bandera_nombre
  ) |>
  mutate(
    mediana_cadena = median(productos_sucursal)
  ) |>
  summarise(
    sucursales_totales = n(),
    
    sucursales_muy_bajas = sum(
      productos_sucursal <
        0.25 * mediana_cadena
    ),
    
    porcentaje_muy_bajas =
      sucursales_muy_bajas /
      sucursales_totales * 100,
    
    .groups = "drop"
  ) |>
  arrange(
    desc(porcentaje_muy_bajas)
  )

View(resumen_sucursales_muy_bajas)

# Se identifican solamente 6 sucursales con una cobertura inferior
# al 25% de la mediana de su propia cadena.
#
# Los casos corresponden a:
#
# - La Anónima: 1 de 22 sucursales (4,5%)
# - Disco: 1 de 25 sucursales (4,0%)
# - Express: 3 de 77 sucursales (3,9%)
# - COTO: 1 de 47 sucursales (2,1%)
#
# Las restantes diez cadenas no presentan sucursales dentro de
# este criterio de cobertura muy baja.
#
# Por lo tanto, los casos de baja cobertura resultan puntuales y
# representan una proporción reducida de las sucursales relevadas.
#
# No se observa evidencia de un problema generalizado de cobertura
# que invalide la utilización de la cantidad de sucursales observadas
# como medida de Presencia dentro del índice compuesto.

# ------------------------------------------------------------
# 22.1.3 CONTROL DE ROBUSTEZ DE LA DIMENSION PRESENCIA
# ------------------------------------------------------------

# Construir la comparación entre la presencia original
# y la presencia ajustada por cobertura

comparacion_presencia <- resumen_sucursales_muy_bajas |>
  transmute(
    comercio_bandera_nombre,
    
    sucursales_originales = sucursales_totales,
    
    sucursales_excluidas = sucursales_muy_bajas,
    
    sucursales_ajustadas =
      sucursales_totales - sucursales_muy_bajas
  )

View(comparacion_presencia)
# Como análisis de sensibilidad, comparamos la dimensión Presencia
# utilizada en el índice con un escenario ajustado en el que se
# excluyen provisoriamente las sucursales identificadas con una
# cobertura de productos inferior al 25% de la mediana de su cadena.
#
# El objetivo es verificar si estos casos de cobertura muy baja
# modifican de manera relevante la medición de Presencia.

comparacion_presencia_norm <- comparacion_presencia |>
  mutate(
    
    # Normalización original
    presencia_norm_original = (
      log(sucursales_originales) -
        min(log(sucursales_originales))
    ) / (
      max(log(sucursales_originales)) -
        min(log(sucursales_originales))
    ) * 100,
    
    # Normalización excluyendo provisoriamente
    # las sucursales de cobertura muy baja
    presencia_norm_ajustada = (
      log(sucursales_ajustadas) -
        min(log(sucursales_ajustadas))
    ) / (
      max(log(sucursales_ajustadas)) -
        min(log(sucursales_ajustadas))
    ) * 100,
    
    diferencia_norm =
      presencia_norm_ajustada -
      presencia_norm_original
  )

View(
  comparacion_presencia_norm |>
    arrange(
      presencia_norm_original
    ) |>
    mutate(
      across(
        c(
          presencia_norm_original,
          presencia_norm_ajustada,
          diferencia_norm
        ),
        ~ round(.x, 2)
      )
    )
)

spearman_presencia_control <- cor(
  comparacion_presencia_norm$presencia_norm_original,
  comparacion_presencia_norm$presencia_norm_ajustada,
  method = "spearman"
)

round(
  spearman_presencia_control,
  3
)


# La comparación entre la Presencia original y la Presencia ajustada
# muestra que la exclusión provisoria de las sucursales con cobertura
# muy baja produce modificaciones reducidas en los valores normalizados.
#
# Las mayores diferencias se observan en La Anónima (-1,13 puntos),
# Disco (-1,00), Express (-0,97) y COTO (-0,52).
#
# En las restantes cadenas no se observan modificaciones
# en los valores normalizados de Presencia.
#
# La correlación de Spearman entre la Presencia original y la
# Presencia ajustada es de 1,000, lo que indica que el orden relativo
# de las cadenas permanece exactamente igual en ambos escenarios.
#
# Por lo tanto, los casos de cobertura muy baja no generan un impacto
# relevante sobre la dimensión Presencia.
#
# En consecuencia, se mantienen todas las sucursales relevadas
# en la especificación definitiva del índice compuesto.



# ------------------------------------------------------------
# 22.2 UNIR LAS TRES DIMENSIONES
# ------------------------------------------------------------
# Integramos en una única tabla:
# - índice relativo de precios
# - amplitud de surtido
# - cantidad de sucursales

indice_compuesto_comercial <- indice_precios_relativos |>
  select(
    comercio_bandera_nombre,
    indice_precio = indice_precios_relativos
  ) |>
  left_join(
    dimensiones_cadena,
    by = "comercio_bandera_nombre"
  )

View(
  indice_compuesto_comercial |>
    mutate(
      indice_precio = round(indice_precio, 2),
      surtido = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 1
      )(surtido)
    )
)

# ------------------------------------------------------------
# 22.3 NORMALIZACION DE LAS TRES VARIABLES
# ------------------------------------------------------------

# Para poder combinar Precio, Surtido y Presencia en un único índice,
# llevamos las tres dimensiones a una escala común de 0 a 100.
#
# En Precio se invierte la escala porque un menor nivel de precios
# representa una mayor competitividad.
#
# En Surtido y Presencia se aplica previamente una transformación
# logarítmica para reducir la influencia de valores muy elevados
# y representar rendimientos decrecientes.

indice_compuesto_comercial <- indice_compuesto_comercial |>
  mutate(
    
    # Transformaciones logaritmicas
    log_surtido = log(surtido),
    log_sucursales = log(sucursales),
    
    # PRECIO
    # Menor índice de precios = mayor puntuación competitiva.
    precio_norm = (
      max(indice_precio) - indice_precio
    ) / (
      max(indice_precio) - min(indice_precio)
    ) * 100,
    
    # SURTIDO
    # Mayor surtido = mayor competitividad.
    # Se aplica logaritmo antes de normalizar.
    surtido_norm = (
      log_surtido - min(log_surtido)
    ) / (
      max(log_surtido) - min(log_surtido)
    ) * 100,
    
    # PRESENCIA
    # Mayor cantidad de sucursales = mayor competitividad.
    # Se aplica logaritmo antes de normalizar.
    presencia_norm = (
      log_sucursales - min(log_sucursales)
    ) / (
      max(log_sucursales) - min(log_sucursales)
    ) * 100
  )

View(
  indice_compuesto_comercial |>
    select(
      comercio_bandera_nombre,
      surtido,
      log_surtido,
      surtido_norm,
      sucursales,
      log_sucursales,
      presencia_norm
    ) |>
    arrange(desc(surtido))
)

# ------------------------------------------------------------
# 22.3.1 CONTROL DE DISPERSION DE LAS DIMENSIONES NORMALIZADAS
# ------------------------------------------------------------

# Aunque las tres dimensiones se encuentran expresadas en una
# escala común de 0 a 100, pueden presentar distintos niveles
# de dispersión entre cadenas.
#
# Una mayor dispersión implica una mayor capacidad de esa dimensión
# para generar diferencias en el índice compuesto, aun cuando
# todas reciban la misma ponderación.
#
# Este control permite verificar si alguna dimensión presenta
# una variabilidad considerablemente superior al resto.

dispersion_dimensiones <- indice_compuesto_comercial |>
  summarise(
    precio_media = mean(precio_norm),
    precio_desvio = sd(precio_norm),
    
    surtido_media = mean(surtido_norm),
    surtido_desvio = sd(surtido_norm),
    
    presencia_media = mean(presencia_norm),
    presencia_desvio = sd(presencia_norm)
  )

dispersion_dimensiones

# Las tres dimensiones presentan niveles de dispersión diferentes,
# aun después de haber sido normalizadas en una escala común de 0 a 100.
#
# Precio presenta un desvío estándar de 24,0 y Presencia de 25,6,
# mientras que Surtido alcanza un desvío de 32,5.
#
# Por lo tanto, Surtido presenta una variabilidad mayor entre las
# cadenas analizadas y, en consecuencia, posee una mayor capacidad
# para generar diferencias en el índice compuesto, aun cuando las
# tres dimensiones reciban la misma ponderación formal.
#
# Sin embargo, la diferencia de dispersión no resulta suficiente
# para concluir que exista una distorsión del índice.
#
# La mayor variabilidad de Surtido también refleja diferencias reales
# entre los perfiles comerciales de las cadenas.
#
# Por este motivo, se mantiene la ponderación igualitaria y se evalúa
# posteriormente la robustez del índice mediante análisis de sensibilidad
# y eliminación individual de dimensiones.


# ------------------------------------------------------------
# 22.4 PONDERACION Y AGREGACION
# ------------------------------------------------------------

# Se utilizan pesos iguales para las tres dimensiones:
#
# Precio     = 1/3
# Surtido    = 1/3
# Presencia  = 1/3
#
# De esta manera, ninguna dimensión domina por construcción
# el resultado final del índice.

indice_compuesto_comercial <- indice_compuesto_comercial |>
  mutate(
    
    indice_competitividad_comercial = (
      precio_norm +
        surtido_norm +
        presencia_norm
    ) / 3
    
  ) |>
  arrange(
    desc(indice_competitividad_comercial)
  )

View(
  indice_compuesto_comercial |>
    select(
      comercio_bandera_nombre,
      indice_precio,
      surtido,
      sucursales,
      precio_norm,
      surtido_norm,
      presencia_norm,
      indice_competitividad_comercial
    ) |>
    mutate(
      indice_precio = round(indice_precio, 2),
      surtido = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 1
      )(surtido),
      across(
        c(
          precio_norm,
          surtido_norm,
          presencia_norm,
          indice_competitividad_comercial
        ),
        ~ round(.x, 2)
      )
    )
)

# Bajo una ponderación igualitaria de las tres dimensiones,
# Carrefour ocupa el primer lugar del ranking de competitividad,
# seguido muy de cerca por Maxi.
#
# Ambas cadenas alcanzan posiciones elevadas mediante perfiles diferentes:
# Carrefour se destaca principalmente por su amplitud de surtido,
# mientras que Maxi presenta la mayor competitividad relativa de precios.
#
# Changomas e HiperChangomas ocupan el tercer y cuarto lugar,
# favorecidas principalmente por sus elevados niveles de surtido.
#
# Supermercados DIA se ubica en el quinto puesto. Su principal fortaleza
# continúa siendo la Presencia comercial, aunque presenta el menor
# nivel relativo de Surtido.
#
# La transformación logarítmica aplicada a Surtido reduce la influencia
# de los valores extremos y permite una diferenciación más equilibrada
# entre cadenas con niveles intermedios de variedad.
#
# Este ranking constituye el nuevo escenario base para el análisis
# de sensibilidad del índice.


# ------------------------------------------------------------
# 22.5 CONTROL DE CORRELACION ENTRE DIMENSIONES
# ------------------------------------------------------------

# Analizamos la relación entre las tres dimensiones del índice
# mediante la correlación de Spearman.
#
# El objetivo es verificar si Precio, Surtido y Presencia aportan
# información diferenciada o si existe una redundancia elevada
# entre alguna de ellas.

correlacion_dimensiones <- indice_compuesto_comercial |>
  select(
    precio_norm,
    surtido_norm,
    presencia_norm
  ) |>
  cor(
    method = "spearman"
  )

round(
  correlacion_dimensiones,
  2
)


# La matriz de correlaciones muestra que las tres dimensiones presentan
# relaciones bajas o moderadas entre sí.
#
# Precio y surtido presentan una correlación positiva débil (0,28),
# lo que indica una asociación limitada entre ambas dimensiones.
#
# Precio y presencia presentan una correlación prácticamente nula (-0,07),
# mostrando que el nivel relativo de precios presenta muy poca asociación
# con la cantidad de sucursales de cada cadena.
#
# Surtido y presencia presentan una correlación negativa moderada (-0,50),
# aunque esta relación no es uniforme entre todas las cadenas.
#
# Existen cadenas donde surtido y presencia evolucionan en el mismo sentido,
# como Carrefour, y otras con perfiles opuestos, como DIA, Express,
# SuperChangomas, Changomas e HiperChangomas.
#
# Ninguna de las correlaciones alcanza valores próximos a +1 o -1,
# por lo que no se observa una redundancia fuerte entre las dimensiones.
#
# En consecuencia, Precio, Surtido y Presencia aportan información
# diferenciada y resulta razonable mantener las tres dimensiones
# dentro del índice compuesto de competitividad comercial.


# ============================================================
# 23. ANALISIS DE SENSIBILIDAD DE LOS PONDERADORES
# ============================================================

# ------------------------------------------------------------
# 23.1 ESCENARIO BASE - PONDERACION IGUALITARIA
# ------------------------------------------------------------

# El escenario base asigna el mismo peso a las tres dimensiones:
#
# Precio     = 33,3%
# Surtido    = 33,3%
# Presencia  = 33,3%

# Este escenario representa la especificación base del índice,
# en la cual Precio, Surtido y Presencia reciben igual ponderación.
#
# El ranking obtenido funcionará como referencia para medir cuánto
# cambia la posición de cada cadena cuando se modifica el peso
# asignado a las distintas dimensiones.
#
# Cuanto menor sea el cambio de posiciones frente a los escenarios
# alternativos, mayor será la robustez del índice.

escenario_base <- indice_compuesto_comercial |>
  mutate(
    indice_escenario_base = indice_competitividad_comercial,
    
    ranking_base = rank(
      -indice_escenario_base,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_base
  )

View(
  escenario_base |>
    select(
      comercio_bandera_nombre,
      precio_norm,
      surtido_norm,
      presencia_norm,
      indice_escenario_base,
      ranking_base
    ) |>
    mutate(
      across(
        c(
          precio_norm,
          surtido_norm,
          presencia_norm,
          indice_escenario_base
        ),
        ~ round(.x, 2)
      )
    )
)

# Bajo una ponderación igualitaria de las tres dimensiones,
# Carrefour ocupa el primer lugar del ranking de competitividad,
# seguido muy de cerca por Maxi.
#
# Changomas e HiperChangomas se ubican en el tercer y cuarto lugar,
# favorecidas principalmente por sus elevados niveles de Surtido.
#
# Supermercados DIA ocupa el quinto puesto y presenta un perfil
# claramente diferenciado, sustentado principalmente por su elevada
# Presencia comercial.
#
# Las primeras posiciones muestran perfiles competitivos distintos:
# Carrefour se destaca por Surtido, Maxi por Precio y DIA por Presencia.
#
# Este ranking constituye el escenario base contra el cual se evaluarán
# los cambios producidos por distintas alternativas de ponderación.


# ------------------------------------------------------------
# 23.2 ALTERNATIVA 1 - MAYOR PONDERACION AL PRECIO
# ------------------------------------------------------------

# En este escenario se incrementa la importancia de la dimensión Precio:
#
# Precio     = 50%
# Surtido    = 25%
# Presencia  = 25%
#
# El objetivo es analizar cómo cambia el ranking cuando la competitividad
# de precios adquiere mayor relevancia.

alternativa_1_precio <- indice_compuesto_comercial |>
  mutate(
    indice_alternativa_1 =
      0.50 * precio_norm +
      0.25 * surtido_norm +
      0.25 * presencia_norm,
    
    ranking_alternativa_1 = rank(
      -indice_alternativa_1,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_alternativa_1
  )

View(
  alternativa_1_precio |>
    select(
      comercio_bandera_nombre,
      precio_norm,
      surtido_norm,
      presencia_norm,
      indice_alternativa_1,
      ranking_alternativa_1
    ) |>
    mutate(
      across(
        c(
          precio_norm,
          surtido_norm,
          presencia_norm,
          indice_alternativa_1
        ),
        ~ round(.x, 2)
      )
    )
)

# ------------------------------------------------------------
# 23.2.1 COMPARACION CON EL ESCENARIO BASE
# ------------------------------------------------------------

# cambio_posicion > 0  = mejora posiciones
# cambio_posicion = 0  = mantiene su posición
# cambio_posicion < 0  = pierde posiciones

comparacion_alternativa_1 <- escenario_base |>
  select(
    comercio_bandera_nombre,
    ranking_base
  ) |>
  left_join(
    alternativa_1_precio |>
      select(
        comercio_bandera_nombre,
        ranking_alternativa_1
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cambio_posicion =
      ranking_base - ranking_alternativa_1
  ) |>
  arrange(
    ranking_base
  )

View(comparacion_alternativa_1)

# ------------------------------------------------------------
# 23.2.2 SPEARMAN - ROBUSTEZ ANTE MAYOR PESO DEL PRECIO
# ------------------------------------------------------------

# Comparamos el ranking del escenario base con el ranking obtenido
# al otorgar una mayor ponderación a la dimensión Precio.

spearman_alternativa_1 <- cor(
  comparacion_alternativa_1$ranking_base,
  comparacion_alternativa_1$ranking_alternativa_1,
  method = "spearman"
)

round(
  spearman_alternativa_1,
  3
)

# La correlación de Spearman entre el ranking del escenario base
# y el escenario con mayor ponderación al Precio es de 0,969.
#
# Este valor, muy cercano a 1, indica una muy alta estabilidad
# del ordenamiento de las cadenas.
#
# Al aumentar el peso del Precio del 33,3% al 50%, Maxi pasa
# del segundo al primer lugar, mientras que Carrefour desciende
# del primero al segundo.
#
# Supermercados DIA mejora dos posiciones, pasando del puesto
# 5 al puesto 3, y Vea también mejora dos posiciones.
#
# Changomas e HiperChangomas pierden una posición cada una,
# al igual que COTO y Cooperativa Obrera.
#
# El resto de las cadenas mantiene su posición.
#
# En conclusión, el ranking continúa mostrando una elevada robustez
# frente a un aumento de la importancia asignada a la dimensión Precio.

# ------------------------------------------------------------
# 23.3 ALTERNATIVA 2 - MAYOR PONDERACION AL SURTIDO
# ------------------------------------------------------------

# En este escenario se incrementa la importancia de la dimensión Surtido:
#
# Precio     = 25%
# Surtido    = 50%
# Presencia  = 25%
#
# El objetivo es analizar cómo cambia el ranking cuando la amplitud
# del surtido adquiere mayor relevancia.

alternativa_2_surtido <- indice_compuesto_comercial |>
  mutate(
    indice_alternativa_2 =
      0.25 * precio_norm +
      0.50 * surtido_norm +
      0.25 * presencia_norm,
    
    ranking_alternativa_2 = rank(
      -indice_alternativa_2,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_alternativa_2
  )

View(
  alternativa_2_surtido |>
    select(
      comercio_bandera_nombre,
      precio_norm,
      surtido_norm,
      presencia_norm,
      indice_alternativa_2,
      ranking_alternativa_2
    ) |>
    mutate(
      across(
        c(
          precio_norm,
          surtido_norm,
          presencia_norm,
          indice_alternativa_2
        ),
        ~ round(.x, 2)
      )
    )
)

# ------------------------------------------------------------
# 23.3.1 COMPARACION CON EL ESCENARIO BASE
# ------------------------------------------------------------

comparacion_alternativa_2 <- escenario_base |>
  select(
    comercio_bandera_nombre,
    ranking_base
  ) |>
  left_join(
    alternativa_2_surtido |>
      select(
        comercio_bandera_nombre,
        ranking_alternativa_2
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cambio_posicion =
      ranking_base - ranking_alternativa_2
  ) |>
  arrange(
    ranking_base
  )

View(comparacion_alternativa_2)

# ------------------------------------------------------------
# 23.3.2 SPEARMAN - ROBUSTEZ ANTE MAYOR PESO DEL SURTIDO
# ------------------------------------------------------------

spearman_alternativa_2 <- cor(
  comparacion_alternativa_2$ranking_base,
  comparacion_alternativa_2$ranking_alternativa_2,
  method = "spearman"
)

round(
  spearman_alternativa_2,
  3
)

# La correlación de Spearman entre el ranking del escenario base
# y el escenario con mayor ponderación al Surtido es de 0,868.
#
# El valor continúa mostrando una asociación alta entre ambos rankings,
# aunque se observan cambios relevantes en algunas posiciones.
#
# Carrefour mantiene el primer puesto, favorecido por presentar
# el mayor nivel relativo de Surtido.
#
# Changomas e HiperChangomas mejoran una posición cada una,
# mientras que SuperChangomas mejora tres posiciones,
# pasando del puesto 7 al puesto 4.
#
# Maxi pierde tres posiciones, pasando del puesto 2 al puesto 5,
# ya que su principal fortaleza se encuentra en la dimensión Precio.
#
# Supermercados DIA presenta el mayor descenso, pasando del puesto
# 5 al puesto 10, debido a que su fortaleza principal se encuentra
# en Presencia y presenta el menor nivel relativo de Surtido.
#
# Express también pierde tres posiciones y pasa del puesto 11 al 14.
#
# COTO, Cooperativa Obrera, Vea, Disco, Jumbo y La Anónima
# mejoran una posición cada una.
#
# Market mantiene su posición.
#
# En conclusión, el ranking mantiene una asociación alta con el
# escenario base, aunque muestra una sensibilidad mayor cuando
# se incrementa la ponderación del Surtido.

# ------------------------------------------------------------
# 23.4 ALTERNATIVA 3 - MAYOR PONDERACION A LA PRESENCIA
# ------------------------------------------------------------

# En este escenario se incrementa la importancia de la dimensión Presencia:
#
# Precio     = 25%
# Surtido    = 25%
# Presencia  = 50%
#
# El objetivo es analizar cómo cambia el ranking cuando la cobertura
# territorial de las cadenas adquiere mayor relevancia.

alternativa_3_presencia <- indice_compuesto_comercial |>
  mutate(
    indice_alternativa_3 =
      0.25 * precio_norm +
      0.25 * surtido_norm +
      0.50 * presencia_norm,
    
    ranking_alternativa_3 = rank(
      -indice_alternativa_3,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_alternativa_3
  )

View(
  alternativa_3_presencia |>
    select(
      comercio_bandera_nombre,
      precio_norm,
      surtido_norm,
      presencia_norm,
      indice_alternativa_3,
      ranking_alternativa_3
    ) |>
    mutate(
      across(
        c(
          precio_norm,
          surtido_norm,
          presencia_norm,
          indice_alternativa_3
        ),
        ~ round(.x, 2)
      )
    )
)

# ------------------------------------------------------------
# 23.4.1 COMPARACION CON EL ESCENARIO BASE
# ------------------------------------------------------------

comparacion_alternativa_3 <- escenario_base |>
  select(
    comercio_bandera_nombre,
    ranking_base
  ) |>
  left_join(
    alternativa_3_presencia |>
      select(
        comercio_bandera_nombre,
        ranking_alternativa_3
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cambio_posicion =
      ranking_base - ranking_alternativa_3
  ) |>
  arrange(
    ranking_base
  )

View(comparacion_alternativa_3)

# ------------------------------------------------------------
# 23.4.2 SPEARMAN - ROBUSTEZ ANTE MAYOR PESO DE LA PRESENCIA
# ------------------------------------------------------------

spearman_alternativa_3 <- cor(
  comparacion_alternativa_3$ranking_base,
  comparacion_alternativa_3$ranking_alternativa_3,
  method = "spearman"
)

round(
  spearman_alternativa_3,
  3
)

# La correlación de Spearman entre el ranking del escenario base
# y el escenario con mayor ponderación a la Presencia es de 0,767.
#
# La asociación entre ambos rankings continúa siendo positiva,
# aunque es menor que en los escenarios con mayor peso al Precio
# (0,969) y al Surtido (0,868).
#
# Esto indica que el ranking es más sensible cuando aumenta
# la importancia asignada a la dimensión Presencia.
#
# Supermercados DIA presenta una de las mayores mejoras,
# pasando del puesto 5 al puesto 1, favorecido por presentar
# el máximo valor relativo de Presencia.
#
# Cooperativa Obrera mejora cinco posiciones, pasando del puesto
# 9 al puesto 4, mientras que COTO mejora tres posiciones,
# del puesto 8 al puesto 5.
#
# Vea y Express mejoran una posición cada una.
#
# En sentido contrario, Changomas presenta el mayor descenso,
# pasando del puesto 3 al puesto 8.
#
# SuperChangomas pierde cuatro posiciones, mientras que
# HiperChangomas pierde tres.
#
# Carrefour y Maxi pierden una posición, aunque ambos continúan
# ubicándose entre los primeros lugares del ranking.
#
# Market y Disco mantienen su posición.
#
# En conclusión, aumentar la ponderación de Presencia produce
# los mayores cambios en el ordenamiento respecto de los otros
# escenarios analizados, por lo que esta dimensión genera la
# mayor sensibilidad del ranking.

# ------------------------------------------------------------
# 23.5 CONCLUSION GENERAL DEL ANALISIS DE SENSIBILIDAD
# ------------------------------------------------------------

# La sensibilidad del ranking varía según la dimensión cuya
# ponderación se incrementa.
#
# Cuando se prioriza Precio, la correlación de Spearman con
# el escenario base es de 0,969, indicando una muy alta estabilidad.
#
# Cuando se prioriza Surtido, Spearman disminuye a 0,868.
# El ranking mantiene una asociación alta con el escenario base,
# aunque aparecen mayores cambios de posición.
#
# Cuando se prioriza Presencia, Spearman es de 0,767,
# siendo el escenario que genera las mayores modificaciones
# en el ordenamiento.
#
# En conjunto, el índice presenta una estructura general estable
# frente a cambios relevantes en los ponderadores, aunque la
# sensibilidad no es igual para las tres dimensiones.
#
# Precio es la dimensión cuya mayor ponderación genera menor
# alteración del ranking, mientras que Presencia produce
# los cambios más importantes.
#
# El escenario de Surtido ocupa una situación intermedia.
#
# Por lo tanto, el índice puede considerarse robusto en términos
# generales, aunque algunas posiciones dependen de la importancia
# relativa asignada a cada dimensión.


# ============================================================
# 24. ANALISIS DE DEPENDENCIA POR DIMENSION
# ============================================================

# ------------------------------------------------------------
# 24.1 INDICE SIN LA DIMENSION PRECIO
# ------------------------------------------------------------

# Se elimina la dimensión Precio y se redistribuye su peso
# entre Surtido y Presencia.
#
# Surtido    = 50%
# Presencia  = 50%
#
# El objetivo es evaluar cuánto cambia el ranking cuando
# la dimensión Precio deja de formar parte del índice.

escenario_sin_precio <- indice_compuesto_comercial |>
  mutate(
    indice_sin_precio =
      0.50 * surtido_norm +
      0.50 * presencia_norm,
    
    ranking_sin_precio = rank(
      -indice_sin_precio,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_sin_precio
  )

View(
  escenario_sin_precio |>
    select(
      comercio_bandera_nombre,
      surtido_norm,
      presencia_norm,
      indice_sin_precio,
      ranking_sin_precio
    ) |>
    mutate(
      across(
        c(
          surtido_norm,
          presencia_norm,
          indice_sin_precio
        ),
        ~ round(.x, 2)
      )
    )
)

# ------------------------------------------------------------
# 24.1.1 COMPARACION CON EL ESCENARIO BASE
# ------------------------------------------------------------

comparacion_sin_precio <- escenario_base |>
  select(
    comercio_bandera_nombre,
    ranking_base
  ) |>
  left_join(
    escenario_sin_precio |>
      select(
        comercio_bandera_nombre,
        ranking_sin_precio
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cambio_posicion =
      ranking_base - ranking_sin_precio
  ) |>
  arrange(
    ranking_base
  )

View(comparacion_sin_precio)

# ------------------------------------------------------------
# 24.1.2 SPEARMAN - DEPENDENCIA DE LA DIMENSION PRECIO
# ------------------------------------------------------------

spearman_sin_precio <- cor(
  comparacion_sin_precio$ranking_base,
  comparacion_sin_precio$ranking_sin_precio,
  method = "spearman"
)

round(
  spearman_sin_precio,
  3
)

# La correlación de Spearman entre el ranking base y el ranking
# calculado sin la dimensión Precio es de 0,767.
#
# Este valor muestra una asociación positiva relativamente alta,
# aunque la eliminación de Precio produce cambios relevantes
# en determinadas cadenas.
#
# El caso más significativo es Maxi, que pasa del puesto 2 al
# puesto 9. Esto confirma que su elevada posición en el índice
# base está fuertemente explicada por su competitividad de precios.
#
# En sentido contrario, COTO mejora cinco posiciones, pasando
# del puesto 8 al puesto 3, mientras que Cooperativa Obrera
# mejora cuatro posiciones, del puesto 9 al puesto 5.
#
# HiperChangomas mejora dos posiciones y alcanza el segundo lugar.
# Disco también mejora dos posiciones.
#
# Carrefour mantiene el primer puesto aun sin considerar Precio,
# mostrando que su posición competitiva también se sostiene
# mediante su elevado Surtido y su nivel de Presencia.
#
# Changomas, DIA, Market, SuperChangomas, Vea, Express y Jumbo
# pierden una posición cada una.
#
# En conclusión, Precio aporta información relevante al índice:
# su eliminación modifica el ordenamiento de varias cadenas,
# aunque la estructura general del ranking mantiene una asociación
# relativamente alta con el escenario base.

# ------------------------------------------------------------
# 24.2 INDICE SIN LA DIMENSION SURTIDO
# ------------------------------------------------------------

# Se elimina la dimensión Surtido y se redistribuye su peso
# entre Precio y Presencia.
#
# Precio     = 50%
# Presencia  = 50%
#
# El objetivo es evaluar cuánto cambia el ranking cuando
# la dimensión Surtido deja de formar parte del índice.

escenario_sin_surtido <- indice_compuesto_comercial |>
  mutate(
    indice_sin_surtido =
      0.50 * precio_norm +
      0.50 * presencia_norm,
    
    ranking_sin_surtido = rank(
      -indice_sin_surtido,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_sin_surtido
  )

View(
  escenario_sin_surtido |>
    select(
      comercio_bandera_nombre,
      precio_norm,
      presencia_norm,
      indice_sin_surtido,
      ranking_sin_surtido
    ) |>
    mutate(
      across(
        c(
          precio_norm,
          presencia_norm,
          indice_sin_surtido
        ),
        ~ round(.x, 2)
      )
    )
)

# ------------------------------------------------------------
# 24.2.1 COMPARACION CON EL ESCENARIO BASE
# ------------------------------------------------------------

comparacion_sin_surtido <- escenario_base |>
  select(
    comercio_bandera_nombre,
    ranking_base
  ) |>
  left_join(
    escenario_sin_surtido |>
      select(
        comercio_bandera_nombre,
        ranking_sin_surtido
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cambio_posicion =
      ranking_base - ranking_sin_surtido
  ) |>
  arrange(
    ranking_base
  )

View(comparacion_sin_surtido)

# ------------------------------------------------------------
# 24.2.2 SPEARMAN - DEPENDENCIA DE LA DIMENSION SURTIDO
# ------------------------------------------------------------

spearman_sin_surtido <- cor(
  comparacion_sin_surtido$ranking_base,
  comparacion_sin_surtido$ranking_sin_surtido,
  method = "spearman"
)

round(
  spearman_sin_surtido,
  3
)

# La correlación de Spearman entre el ranking base y el ranking
# calculado sin la dimensión Surtido es de 0,468.
#
# Este valor muestra una asociación moderada entre ambos rankings
# y evidencia cambios importantes en el ordenamiento de las cadenas.
#
# Por lo tanto, la dimensión Surtido tiene una incidencia relevante
# en la estructura del índice compuesto.
#
# Carrefour pasa del puesto 1 al puesto 6 cuando se elimina Surtido,
# mostrando que una parte importante de su posición competitiva
# está explicada por su elevada amplitud de oferta.
#
# Changomas e HiperChangomas presentan descensos aún mayores,
# perdiendo seis posiciones cada una.
#
# SuperChangomas también resulta afectada y pierde cuatro posiciones.
#
# En sentido contrario, Express presenta la mayor mejora,
# pasando del puesto 11 al puesto 4.
#
# Cooperativa Obrera mejora seis posiciones, Vea mejora cinco
# y Supermercados DIA avanza cuatro posiciones hasta alcanzar
# el primer lugar.
#
# Maxi y COTO mantienen sus posiciones, mientras que Market y Jumbo
# pierden una posición cada uno.
#
# En conclusión, la eliminación de Surtido produce modificaciones
# sustanciales en el ranking, indicando que esta dimensión aporta
# información diferenciada y tiene un peso importante en el
# posicionamiento relativo de las cadenas.

# ------------------------------------------------------------
# 24.3 INDICE SIN LA DIMENSION PRESENCIA
# ------------------------------------------------------------

# Se elimina la dimensión Presencia y se redistribuye su peso
# entre Precio y Surtido.
#
# Precio     = 50%
# Surtido    = 50%
#
# El objetivo es evaluar cuánto cambia el ranking cuando
# la dimensión Presencia deja de formar parte del índice.

escenario_sin_presencia <- indice_compuesto_comercial |>
  mutate(
    indice_sin_presencia =
      0.50 * precio_norm +
      0.50 * surtido_norm,
    
    ranking_sin_presencia = rank(
      -indice_sin_presencia,
      ties.method = "min"
    )
  ) |>
  arrange(
    ranking_sin_presencia
  )
View(
  escenario_sin_presencia |>
    select(
      comercio_bandera_nombre,
      precio_norm,
      surtido_norm,
      indice_sin_presencia,
      ranking_sin_presencia
    ) |>
    mutate(
      across(
        c(
          precio_norm,
          surtido_norm,
          indice_sin_presencia
        ),
        ~ round(.x, 2)
      )
    )
)

# ------------------------------------------------------------
# 24.3.1 COMPARACION CON EL ESCENARIO BASE
# ------------------------------------------------------------

comparacion_sin_presencia <- escenario_base |>
  select(
    comercio_bandera_nombre,
    ranking_base
  ) |>
  left_join(
    escenario_sin_presencia |>
      select(
        comercio_bandera_nombre,
        ranking_sin_presencia
      ),
    by = "comercio_bandera_nombre"
  ) |>
  mutate(
    cambio_posicion =
      ranking_base - ranking_sin_presencia
  ) |>
  arrange(
    ranking_base
  )

View(comparacion_sin_presencia)

# ------------------------------------------------------------
# 24.3.2 SPEARMAN - DEPENDENCIA DE LA DIMENSION PRESENCIA
# ------------------------------------------------------------

spearman_sin_presencia <- cor(
  comparacion_sin_presencia$ranking_base,
  comparacion_sin_presencia$ranking_sin_presencia,
  method = "spearman"
)

round(
  spearman_sin_presencia,
  3
)

# La correlación de Spearman entre el ranking base y el ranking
# calculado sin la dimensión Presencia es de 0,793.
#
# Este valor indica una asociación alta entre ambos rankings,
# aunque se observan cambios relevantes en algunas cadenas.
#
# Supermercados DIA presenta el mayor descenso, pasando del
# puesto 5 al puesto 12. Esto confirma que su posición en el
# índice base depende en gran medida de su elevada Presencia.
#
# Express también resulta afectada y pierde tres posiciones,
# pasando del puesto 11 al puesto 14.
#
# En sentido contrario, SuperChangomas mejora cuatro posiciones,
# mientras que Jumbo mejora tres y Vea dos.
#
# Maxi pasa del segundo al primer lugar, mientras que Carrefour
# desciende del primero al segundo.
#
# Market y Cooperativa Obrera mantienen sus posiciones.
#
# En conclusión, Presencia aporta información relevante al índice,
# aunque su eliminación produce menos modificaciones generales
# que la eliminación de Surtido.


# ------------------------------------------------------------
# 24.4 CONCLUSION GENERAL - DEPENDENCIA POR DIMENSION
# ------------------------------------------------------------

# Al eliminar una dimensión por vez se obtuvieron las siguientes
# correlaciones de Spearman respecto del ranking base:
#
# Sin Precio:     0,767
# Sin Surtido:    0,468
# Sin Presencia:  0,793
#
# La mayor modificación del ranking se produce al eliminar Surtido,
# por lo que esta dimensión presenta la mayor incidencia en la
# estructura del ordenamiento.
#
# La eliminación de Precio también genera cambios relevantes,
# aunque la asociación con el ranking base continúa siendo
# relativamente alta.
#
# Presencia es la dimensión cuya eliminación produce la menor
# modificación general del ranking, aunque resulta determinante
# para cadenas específicas, como Supermercados DIA.
#
# La mayor dependencia observada respecto de Surtido debe
# interpretarse conjuntamente con su mayor dispersión entre cadenas.
# El desvío estándar de Surtido normalizado es de 32,5, superior
# al de Precio (24,0) y Presencia (25,6).
#
# Esto implica que Surtido posee una mayor capacidad para generar
# diferencias entre cadenas, aun bajo una ponderación formal
# igualitaria.
#
# Sin embargo, los análisis de sensibilidad muestran que aumentar
# su ponderación del 33,3% al 50% mantiene una correlación alta
# con el escenario base (Spearman = 0,868).
#
# Por lo tanto, no se interpreta que Surtido distorsione el índice,
# sino que constituye una dimensión especialmente diferenciadora
# dentro del conjunto analizado.
#
# En conjunto, los resultados confirman que Precio, Surtido y
# Presencia aportan información distinta y justifican la construcción
# multidimensional del índice de competitividad comercial.


# ============================================================
# 25. TABLA FINAL DEL INDICE COMPUESTO
# ============================================================

# La tabla final integra las tres dimensiones del índice compuesto:
# Precio, Surtido y Presencia, todas expresadas en una escala común
# de 0 a 100 y con ponderación igualitaria.
#
# Carrefour presenta el mayor índice de competitividad comercial
# con 57,46 puntos, seguido muy de cerca por Maxi con 56,02.
#
# Ambas cadenas alcanzan posiciones elevadas a partir de perfiles
# diferentes: Carrefour se destaca principalmente por su amplitud
# de Surtido, mientras que Maxi obtiene su principal fortaleza
# en la dimensión Precio.
#
# Changomas, HiperChangomas, Supermercados DIA, Market y
# SuperChangomas conforman un grupo intermedio alto, aunque con
# combinaciones diferentes entre las tres dimensiones.
#
# En las posiciones inferiores se encuentran Express, Disco,
# Jumbo y La Anónima, que presentan un desempeño conjunto menor
# dentro de las dimensiones consideradas.
#
# La tabla permite observar que el posicionamiento final no depende
# de una única dimensión, sino de la combinación relativa de
# Precio, Surtido y Presencia de cada cadena.

tabla_final_compuesto <- indice_compuesto_comercial |>
  select(
    comercio_bandera_nombre,
    indice_precio,
    surtido,
    sucursales,
    precio_norm,
    surtido_norm,
    presencia_norm,
    indice_competitividad_comercial
  ) |>
  arrange(
    desc(indice_competitividad_comercial)
  )

View(
  tabla_final_compuesto |>
    mutate(
      indice_precio = round(indice_precio, 2),
      surtido = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 1
      )(surtido),
      across(
        c(
          precio_norm,
          surtido_norm,
          presencia_norm,
          indice_competitividad_comercial
        ),
        ~ round(.x, 2)
      )
    )
)



# ============================================================
# 26. GRAFICO FINAL DEL INDICE COMPUESTO
# ============================================================

# El gráfico permite visualizar de manera directa el ranking final
# del índice compuesto.
#
# Carrefour y Maxi se destacan claramente en las primeras posiciones,
# mientras que el resto de las cadenas presenta niveles intermedios
# o inferiores de competitividad relativa.
#
# La proximidad entre varias cadenas muestra que pequeñas diferencias
# en sus perfiles de Precio, Surtido y Presencia pueden generar
# cambios en el ordenamiento final.


indice_compuesto_grafico <- indice_compuesto_comercial |>
  mutate(
    comercio_bandera_nombre = recode(
      comercio_bandera_nombre,
      "Cooperativa Obrera Limitada de Consumo y Vivienda" = "Coop. Obrera"
    )
  )

grafico_indice_compuesto <- ggplot(
  indice_compuesto_grafico,
  aes(
    x = reorder(
      comercio_bandera_nombre,
      indice_competitividad_comercial
    ),
    y = indice_competitividad_comercial
  )
) +
  geom_col(
    width = 0.7
  ) +
  geom_text(
    aes(
      label = round(
        indice_competitividad_comercial,
        1
      )
    ),
    hjust = -0.15,
    size = 4
  ) +
  coord_flip() +
  labs(
    title = "Índice compuesto de competitividad comercial",
    subtitle = "Precio, surtido y presencia | Ponderación igualitaria",
    x = NULL,
    y = "Índice de competitividad (0-100)"
  ) +
  expand_limits(
    y = max(
      indice_compuesto_grafico$indice_competitividad_comercial
    ) + 5
  ) +
  theme_minimal()

print(grafico_indice_compuesto)

# ============================================================
# 27. HEATMAP DE DIMENSIONES DEL INDICE COMPUESTO
# ============================================================

# El heatmap permite visualizar simultáneamente el desempeño relativo
# de cada cadena en Precio, Surtido y Presencia, junto con el resultado
# final del Índice Compuesto.
#
# Carrefour lidera el índice principalmente por su máximo desempeño
# relativo en Surtido, mientras que Maxi alcanza una posición muy cercana
# gracias a su fuerte ventaja en Precio.
#
# Changomas, HiperChangomas y SuperChangomas presentan perfiles
# especialmente fuertes en Surtido, aunque con menor Presencia relativa.
#
# Supermercados DIA presenta un perfil claramente diferente:
# alcanza el máximo valor en Presencia, pero el mínimo en Surtido.
#
# COTO y Cooperativa Obrera muestran perfiles más equilibrados,
# sin concentrar su desempeño en una única dimensión.
#
# Express presenta una Presencia relativamente elevada, pero su bajo
# desempeño en Precio y Surtido limita su posición en el índice final.

base_heatmap_compuesto <- indice_compuesto_comercial |>
  select(
    comercio_bandera_nombre,
    precio_norm,
    surtido_norm,
    presencia_norm,
    indice_competitividad_comercial
  ) |>
  pivot_longer(
    cols = c(
      precio_norm,
      surtido_norm,
      presencia_norm,
      indice_competitividad_comercial
    ),
    names_to = "dimension",
    values_to = "valor"
  ) |>
  mutate(
    
    # Acortar nombre de Cooperativa Obrera
    comercio_bandera_nombre = case_when(
      stringr::str_detect(
        comercio_bandera_nombre,
        "Cooperativa Obrera"
      ) ~ "Coop. Obrera",
      
      TRUE ~ comercio_bandera_nombre
    ),
    
    # Renombrar dimensiones
    dimension = case_when(
      dimension == "precio_norm" ~ "Precio",
      dimension == "surtido_norm" ~ "Surtido",
      dimension == "presencia_norm" ~ "Presencia",
      dimension == "indice_competitividad_comercial" ~ "Índice compuesto"
    )
  )


# ------------------------------------------------------------
# ORDENAR CADENAS SEGUN INDICE COMPUESTO
# ------------------------------------------------------------

orden_cadenas <- indice_compuesto_comercial |>
  mutate(
    comercio_bandera_nombre = case_when(
      stringr::str_detect(
        comercio_bandera_nombre,
        "Cooperativa Obrera"
      ) ~ "Coop. Obrera",
      
      TRUE ~ comercio_bandera_nombre
    )
  ) |>
  arrange(
    desc(indice_competitividad_comercial)
  ) |>
  pull(
    comercio_bandera_nombre
  )


# ------------------------------------------------------------
# DEFINIR ORDEN DE FILAS Y COLUMNAS
# ------------------------------------------------------------

base_heatmap_compuesto <- base_heatmap_compuesto |>
  mutate(
    
    comercio_bandera_nombre = factor(
      comercio_bandera_nombre,
      levels = rev(orden_cadenas)
    ),
    
    dimension = factor(
      dimension,
      levels = c(
        "Precio",
        "Surtido",
        "Presencia",
        "Índice compuesto"
      )
    )
  )


# ------------------------------------------------------------
# GRAFICO
# ------------------------------------------------------------

grafico_heatmap_compuesto <- ggplot(
  base_heatmap_compuesto,
  aes(
    x = dimension,
    y = comercio_bandera_nombre,
    fill = valor
  )
) +
  
  geom_tile(
    color = "white",
    linewidth = 1.2
  ) +
  
  geom_text(
    aes(
      label = round(valor, 1)
    ),
    size = 4,
    color = "#1F2D3D"
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#F2F7FB",
      "#DCEAF5",
      "#B8D4E8",
      "#7FAFCF",
      "#3F83B2",
      "#1F4E79"
    ),
    limits = c(0, 100),
    name = "Puntaje"
  ) +
  
  labs(
    title = "Desagregación del Índice Compuesto de Competitividad",
    subtitle = "Dimensiones normalizadas en escala 0–100",
    x = NULL,
    y = NULL,
    caption = "Mayor intensidad de color = mejor desempeño relativo en cada dimensión"
  ) +
  
  theme_minimal(
    base_size = 13
  ) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.text.x = element_text(
      size = 11,
      face = "bold",
      color = "#1F3854"
    ),
    
    axis.text.y = element_text(
      size = 10,
      color = "#2E3A45"
    ),
    
    plot.title = element_text(
      size = 17,
      face = "bold",
      color = "#1F3854"
    ),
    
    plot.subtitle = element_text(
      size = 11,
      color = "#4A5A68"
    ),
    
    plot.caption = element_text(
      size = 9,
      color = "#6A737B",
      hjust = 0.5,
      margin = margin(t = 12)
    ),
    
    legend.title = element_text(
      size = 10,
      face = "bold"
    ),
    
    legend.text = element_text(
      size = 9
    )
  )

grafico_heatmap_compuesto

# ============================================================
# 28. EXPORTACIÓN DE RESULTADOS
# ============================================================

# ------------------------------------------------------------
# 28.0 CREACIÓN DE CARPETAS DE EXPORTACIÓN
# ------------------------------------------------------------

ruta_tablas <- "output/tablas/tablas_indice"

ruta_graficos <- "output/graficos/graficos_indice"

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
# 28.1 TABLA CONSOLIDADA DE SENSIBILIDAD DE PONDERADORES
# ------------------------------------------------------------

tabla_sensibilidad <- escenario_base |>
  select(
    comercio_bandera_nombre,
    indice_escenario_base,
    ranking_base
  ) |>
  left_join(
    alternativa_1_precio |>
      select(
        comercio_bandera_nombre,
        indice_alternativa_1,
        ranking_alternativa_1
      ),
    by = "comercio_bandera_nombre"
  ) |>
  left_join(
    alternativa_2_surtido |>
      select(
        comercio_bandera_nombre,
        indice_alternativa_2,
        ranking_alternativa_2
      ),
    by = "comercio_bandera_nombre"
  ) |>
  left_join(
    alternativa_3_presencia |>
      select(
        comercio_bandera_nombre,
        indice_alternativa_3,
        ranking_alternativa_3
      ),
    by = "comercio_bandera_nombre"
  ) |>
  arrange(ranking_base)

View(tabla_sensibilidad)


# ------------------------------------------------------------
# 28.2 TABLA CONSOLIDADA DE DEPENDENCIA POR DIMENSIÓN
# ------------------------------------------------------------

tabla_dependencia <- escenario_base |>
  select(
    comercio_bandera_nombre,
    indice_escenario_base,
    ranking_base
  ) |>
  left_join(
    escenario_sin_precio |>
      select(
        comercio_bandera_nombre,
        indice_sin_precio,
        ranking_sin_precio
      ),
    by = "comercio_bandera_nombre"
  ) |>
  left_join(
    escenario_sin_surtido |>
      select(
        comercio_bandera_nombre,
        indice_sin_surtido,
        ranking_sin_surtido
      ),
    by = "comercio_bandera_nombre"
  ) |>
  left_join(
    escenario_sin_presencia |>
      select(
        comercio_bandera_nombre,
        indice_sin_presencia,
        ranking_sin_presencia
      ),
    by = "comercio_bandera_nombre"
  ) |>
  arrange(ranking_base)

View(tabla_dependencia)


# ------------------------------------------------------------
# 28.3 EXPORTACIÓN DE TABLAS PRINCIPALES
# ------------------------------------------------------------

write_csv(
  indice_precios_relativos,
  file.path(ruta_tablas, "indice_precios_relativos.csv")
)

write_csv(
  resultado_indice,
  file.path(ruta_tablas, "resultado_indice.csv")
)

write_csv(
  base_heatmap,
  file.path(ruta_tablas, "indice_precios_por_categoria.csv")
)

write_csv(
  dimensiones_cadena,
  file.path(ruta_tablas, "surtido_presencia_por_cadena.csv")
)

write_csv(
  tabla_final_compuesto,
  file.path(ruta_tablas, "indice_compuesto_comercial.csv")
)


# ------------------------------------------------------------
# 28.4 EXPORTACIÓN DE TABLAS COMPLEMENTARIAS
# ------------------------------------------------------------

write_csv(
  distribucion_indice_producto,
  file.path(ruta_tablas, "distribucion_indice_producto.csv")
)

write_csv(
  detalle_indice,
  file.path(ruta_tablas, "detalle_indice_producto_cadena.csv")
)

write_csv(
  comparacion_indices,
  file.path(ruta_tablas, "comparacion_media_geometrica_aritmetica.csv")
)

write_csv(
  resumen_cobertura_cadenas,
  file.path(ruta_tablas, "cobertura_sucursales_por_cadena.csv")
)

write_csv(
  cobertura_baja,
  file.path(ruta_tablas, "combinaciones_baja_cobertura.csv")
)

write_csv(
  control_surtido,
  file.path(ruta_tablas, "control_robustez_surtido.csv")
)

write_csv(
  comparacion_presencia_norm,
  file.path(ruta_tablas, "control_robustez_presencia.csv")
)

write_csv(
  dispersion_dimensiones,
  file.path(ruta_tablas, "dispersion_dimensiones.csv")
)

write_csv(
  as.data.frame(correlacion_dimensiones) |>
    tibble::rownames_to_column("dimension"),
  file.path(ruta_tablas, "correlacion_dimensiones.csv")
)

write_csv(
  tabla_sensibilidad,
  file.path(ruta_tablas, "sensibilidad_ponderadores.csv")
)

write_csv(
  tabla_dependencia,
  file.path(ruta_tablas, "dependencia_por_dimension.csv")
)


# ------------------------------------------------------------
# 28.5 EXPORTACIÓN DE GRÁFICOS
# ------------------------------------------------------------

ggsave(
  file.path(ruta_graficos, "distribucion_indice_precios.png"),
  plot = grafico_distribucion_indice,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(ruta_graficos, "indice_precios_relativos.png"),
  plot = grafico_indice_precios,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(ruta_graficos, "diferencia_precios_referencia.png"),
  plot = grafico_diferencia_precios,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(ruta_graficos, "heatmap_precios_categoria.png"),
  plot = grafico_heatmap,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(ruta_graficos, "indice_compuesto_comercial.png"),
  plot = grafico_indice_compuesto,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(ruta_graficos, "heatmap_indice_compuesto.png"),
  plot = grafico_heatmap_compuesto,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

# ------------------------------------------------------------
# 28.7 GUARDAR BASES PARA LA TERCERA ENTREGA
# ------------------------------------------------------------

saveRDS(
  base_candidatos,
  "input/base_candidatos.rds"
)

saveRDS(
  precios_cadena_producto,
  "input/precios_cadena_producto.rds"
)

saveRDS(
  indice_compuesto_comercial,
  "input/indice_compuesto_comercial.rds"
)
