# ============================================================
# TP CIENCIA DE DATOS - SEGUNDA INSTANCIA
# 03 - ANALISIS DE VALORES FALTANTES Y OUTLIERS
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# Carga de la base procesada
# ------------------------------------------------------------

buenos_aires <- readRDS("input/buenos_aires.rds")

dim(buenos_aires)

# ------------------------------------------------------------
# CONFIGURACIÓN DE CARPETAS DE EXPORTACIÓN
# ------------------------------------------------------------

ruta_tablas <- "output/tablas/tablas_faltantes_outliers"

ruta_graficos <- "output/graficos/graficos_faltantes_outliers"

ruta_extremos <- file.path(
  ruta_graficos,
  "graficos_extremos_p1_p99"
)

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

dir.create(
  ruta_extremos,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# Identificación de valores faltantes en variables de interés
# ------------------------------------------------------------

buenos_aires |>
  summarise(
    marca_faltante = sum(is.na(productos_marca) | 
                           str_trim(productos_marca) == ""),
    
    descripcion_faltante = sum(is.na(productos_descripcion) | 
                                 str_trim(productos_descripcion) == ""),
    
    localidad_faltante = sum(is.na(sucursales_localidad) | 
                               str_trim(sucursales_localidad) == ""),
    
    cadena_faltante = sum(is.na(comercio_bandera_nombre) | 
                            str_trim(comercio_bandera_nombre) == ""),
    
    precio_faltante = sum(is.na(productos_precio_lista)),
    
    cantidad_faltante = sum(is.na(productos_cantidad_presentacion) | 
                              productos_cantidad_presentacion <= 0),
    
    unidad_faltante = sum(is.na(productos_unidad_medida_referencia) | 
                            str_trim(productos_unidad_medida_referencia) == "")
  ) |>
  as_tibble() |>
  print(width = Inf)

# Se identificaron dos variables con información
# faltante o inválida:
#
# Marca: 111.836 observaciones (2,08%).
# Cantidad de presentación: 1.209 observaciones (0,0225%).
#
# Las restantes cinco variables analizadas presentan
# una completitud del 100%.
#
# Las cantidades de presentación iguales o menores a cero
# se consideran inválidas por no representar cantidades
# comercialmente coherentes.


# ------------------------------------------------------------
# Tratamiento de valores faltantes
# ------------------------------------------------------------

buenos_aires_faltantes <- buenos_aires |>
  mutate(
    across(
      where(is.character),
      ~ if_else(str_trim(.x) == "", NA_character_, .x)
    ),
    productos_cantidad_presentacion = if_else(
      productos_cantidad_presentacion <= 0,
      NA_real_,
      productos_cantidad_presentacion
    )
  )

# Validación del tratamiento

buenos_aires_faltantes |>
  summarise(
    marca_na = sum(is.na(productos_marca)),
    cantidad_na = sum(is.na(productos_cantidad_presentacion))
  )

dim(buenos_aires_faltantes)

# El tratamiento de valores faltantes no implica
# la eliminación de observaciones.
#
# Se estandarizan los campos vacíos y las cantidades
# de presentación inválidas mediante valores NA.
#
# La base original buenos_aires permanece intacta,
# garantizando la consistencia de los análisis posteriores.


# ------------------------------------------------------------
# Variables de interés para el análisis de faltantes
# ------------------------------------------------------------

variables_analisis <- c(
  "productos_marca",
  "productos_descripcion",
  "productos_precio_lista",
  "productos_cantidad_presentacion",
  "productos_unidad_medida_referencia",
  "comercio_bandera_nombre",
  "sucursales_localidad"
)

# ------------------------------------------------------------
# Porcentaje de valores faltantes por variable
# ------------------------------------------------------------

porcentaje_faltantes <- buenos_aires_faltantes |>
  summarise(
    across(
      all_of(variables_analisis),
      ~ mean(is.na(.x)) * 100
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "pct_na"
  ) |>
  arrange(desc(pct_na)) |>
  mutate(
    pct_na = round(pct_na, 4)
  )

View(porcentaje_faltantes)

# La mayor proporción de valores faltantes corresponde
# a productos_marca (2,0803%), seguida por
# productos_cantidad_presentacion (0,0225%).
#
# Las restantes cinco variables presentan una
# completitud del 100%.


# ------------------------------------------------------------
# Cantidad de valores faltantes por observación
# ------------------------------------------------------------

completitud_registros <- buenos_aires_faltantes |>
  mutate(
    n_na = rowSums(is.na(across(all_of(variables_analisis))))
  ) |>
  count(n_na, name = "registros") |>
  mutate(
    porcentaje = round(registros / sum(registros) * 100, 4)
  )

View(completitud_registros)

# El 97,9118% de las observaciones presenta información
# completa en las siete variables analizadas.
#
# El 2,0735% presenta una única variable faltante,
# mientras que el 0,0146% presenta dos simultáneamente.
#
# En 786 observaciones coinciden la ausencia de marca
# y una cantidad de presentación inválida.
#
# Dado que ninguna de las observaciones presenta
# faltantes en el precio de lista, se mantienen
# los registros para el análisis comparativo de precios.


# ------------------------------------------------------------
# Concentración de valores faltantes por cadena
# ------------------------------------------------------------

faltantes_por_cadena <- buenos_aires_faltantes |>
  group_by(comercio_bandera_nombre) |>
  summarise(
    registros = n(),
    na_marca = sum(is.na(productos_marca)),
    na_cantidad_presentacion = sum(
      is.na(productos_cantidad_presentacion)
    ),
    .groups = "drop"
  ) |>
  mutate(
    pct_marca = round(
      na_marca / registros * 100, 4
    ),
    pct_cantidad = round(
      na_cantidad_presentacion / registros * 100, 4
    )
  ) |>
  arrange(desc(na_marca))

View(faltantes_por_cadena)

# Los valores faltantes de marca se concentran en cuatro
# de las 20 cadenas relevadas:
#
# Supermercados DIA: 77.630 registros (4,2358%).
# Sup. Unicoop:      19.272 registros (100%).
# COTO CICSA:        10.041 registros (2,2152%).
# DEHEZA:             4.893 registros (99,6132%).
#
# Las cantidades de presentación inválidas se concentran
# únicamente en dos cadenas:
#
# Sup. Unicoop:         786 registros (4,0785%).
# Supermercados DIA:    423 registros (0,0231%).
#
# Las restantes 16 cadenas no presentan faltantes
# en ninguna de las dos variables analizadas.
#
# La concentración de faltantes en determinadas cadenas
# sugiere diferencias en las prácticas de registro
# de la información comercial.
#
# Se mantienen las observaciones debido a que los
# identificadores de producto y los precios de lista
# presentan información completa.


# ------------------------------------------------------------
# Tabla general de valores faltantes y completitud
# ------------------------------------------------------------

cuadro_faltantes <- buenos_aires_faltantes |>
  summarise(
    across(
      all_of(variables_analisis),
      ~ sum(is.na(.x))
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "faltantes"
  ) |>
  mutate(
    total_registros = nrow(buenos_aires_faltantes),
    
    porcentaje_faltante = round(
      faltantes / total_registros * 100, 4
    ),
    
    porcentaje_completo = round(
      100 - porcentaje_faltante, 4
    )
  ) |>
  arrange(desc(faltantes))

View(cuadro_faltantes)

# ------------------------------------------------------------
# Decisión sobre el tratamiento de valores faltantes
# ------------------------------------------------------------

# Se decide conservar la totalidad de las 5.375.964
# observaciones de la base procesada.
#
# Las variables fundamentales para la comparación de
# precios entre cadenas presentan información completa.
#
# No se realiza eliminación de registros ni imputación
# de valores faltantes.
#
# La base principal buenos_aires.rds se mantiene intacta
# y constituye el punto de partida para los análisis
# estadísticos y cuantitativos posteriores.



# ------------------------------------------------------------
# Gráfico de valores faltantes en marca
# ------------------------------------------------------------

grafico_faltantes_marca <- faltantes_por_cadena |>
  filter(na_marca > 0) |>
  mutate(
    porcentaje = round(na_marca / sum(na_marca) * 100, 1),
    etiqueta = paste0(porcentaje, "%")
  ) |>
  ggplot(
    aes(
      x = reorder(comercio_bandera_nombre, na_marca),
      y = na_marca
    )
  ) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = etiqueta),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Concentración de valores faltantes en la variable Marca",
    subtitle = "Distribución de los faltantes de marca entre cadenas",
    x = NULL,
    y = "Cantidad de valores faltantes"
  ) +
  theme_minimal()

print(grafico_faltantes_marca)

# ------------------------------------------------------------
# Gráfico de faltantes en cantidad de presentación
# ------------------------------------------------------------

grafico_faltantes_cantidad <- faltantes_por_cadena |>
  filter(na_cantidad_presentacion > 0) |>
  mutate(
    porcentaje = round(
      na_cantidad_presentacion /
        sum(na_cantidad_presentacion) * 100, 1
    ),
    etiqueta = paste0(porcentaje, "%")
  ) |>
  ggplot(
    aes(
      x = reorder(
        comercio_bandera_nombre,
        na_cantidad_presentacion
      ),
      y = na_cantidad_presentacion
    )
  ) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = etiqueta),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Concentración de faltantes en cantidad de presentación",
    subtitle = "Distribución de las cantidades inválidas entre cadenas",
    x = NULL,
    y = "Cantidad de valores faltantes"
  ) +
  theme_minimal()

print(grafico_faltantes_cantidad)

# INTERPRETACIÓN DE LOS GRÁFICOS
#
# Supermercados DIA concentra el 69,4% de los valores
# faltantes de marca, seguido por Sup. Unicoop (17,2%),
# COTO CICSA (9%) y DEHEZA (4,4%).
#
# Las cantidades de presentación inválidas se concentran
# en Sup. Unicoop (65%) y Supermercados DIA (35%).
#
# Los porcentajes representan la participación de cada
# cadena sobre el total de faltantes de cada variable.
#
# Los resultados evidencian que los faltantes se
# concentran en determinadas cadenas comerciales.
#
# Se conservan todas las observaciones, dado que las
# variables fundamentales para el análisis comparativo
# de precios presentan información completa.


# ============================================================
# PARTE 2 - DETECCIÓN Y TRATAMIENTO DE OUTLIERS
# ============================================================

# ------------------------------------------------------------
# Carga de las cadenas seleccionadas
# ------------------------------------------------------------

cadenas_indice <- readRDS(
  "input/cadenas_top14.rds"
)

# ------------------------------------------------------------
# Carga de la canasta definitiva
# ------------------------------------------------------------

canasta_outliers <- readRDS(
  "input/canasta_50_final.rds"
)

# Validación de los archivos cargados

length(cadenas_indice)
nrow(canasta_outliers)

# ------------------------------------------------------------
# Preparación de los productos seleccionados
# ------------------------------------------------------------

productos_candidatos <- canasta_outliers |>
  transmute(
    producto = Producto,
    id_producto = `ID producto`
  )

# Validación de productos seleccionados

nrow(productos_candidatos)
n_distinct(productos_candidatos$id_producto)


# ============================================================
# 1. BASE REDUCIDA PARA ANALISIS DE OUTLIERS
# ============================================================

# El análisis se realiza sobre los mismos 50 productos
# y las mismas 14 cadenas utilizadas posteriormente
# en la construcción del índice.

base_outliers <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_indice
  ) |>
  inner_join(
    productos_candidatos,
    by = "id_producto"
  ) |>
  select(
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

dim(base_outliers)

# Validaciones
n_distinct(base_outliers$id_producto)

n_distinct(base_outliers$comercio_bandera_nombre)



# La base final para el análisis de outliers contiene 40.224
# observaciones correspondientes a los 50 productos de la canasta
# definitiva y las 14 cadenas seleccionadas.
#
# Por lo tanto, la detección de valores extremos se realiza sobre
# exactamente el mismo universo de productos y cadenas utilizado
# posteriormente para construir el índice de precios.
#
# Esto evita que observaciones provenientes de cadenas externas
# modifiquen las distribuciones de precios y los límites utilizados
# para detectar valores extremos.


# ============================================================
# 2. CALCULAR LIMITES IQR POR PRODUCTO
# ============================================================

base_outliers_iqr <- base_outliers |>
  group_by(
    producto,
    id_producto
  ) |>
  mutate(
    q1 = quantile(
      productos_precio_lista,
      0.25,
      na.rm = TRUE
    ),
    
    q3 = quantile(
      productos_precio_lista,
      0.75,
      na.rm = TRUE
    ),
    
    iqr = q3 - q1,
    
    limite_inferior = q1 - 1.5 * iqr,
    
    limite_superior = q3 + 1.5 * iqr,
    
    es_outlier =
      productos_precio_lista < limite_inferior |
      productos_precio_lista > limite_superior
  ) |>
  ungroup()

# ============================================================
# 3. RESUMEN DE OUTLIERS POR PRODUCTO
# ============================================================

resumen_outliers <- base_outliers_iqr |>
  group_by(
    producto,
    id_producto
  ) |>
  summarise(
    observaciones = n(),
    outliers = sum(es_outlier, na.rm = TRUE),
    porcentaje_outliers = round(
      outliers / observaciones * 100,
      2
    ),
    .groups = "drop"
  ) |>
  arrange(desc(porcentaje_outliers))

resumen_outliers


# ============================================================
# 4. REVISAR LIMITES DEL CRITERIO IQR
# ============================================================

limites_outliers <- base_outliers_iqr |>
  group_by(
    producto,
    id_producto
  ) |>
  summarise(
    precio_minimo = min(productos_precio_lista, na.rm = TRUE),
    q1 = first(q1),
    mediana = median(productos_precio_lista, na.rm = TRUE),
    q3 = first(q3),
    iqr = first(iqr),
    limite_inferior = first(limite_inferior),
    limite_superior = first(limite_superior),
    precio_maximo = max(productos_precio_lista, na.rm = TRUE),
    .groups = "drop"
  )

View(limites_outliers)

# ------------------------------------------------------------
# 4.b. separar cuántos outliers están por debajo y cuántos por encima:
# ------------------------------------------------------------

resumen_outliers_detalle <- base_outliers_iqr |>
  group_by(producto) |>
  summarise(
    observaciones = n(),
    
    outliers_inferiores = sum(
      productos_precio_lista < limite_inferior,
      na.rm = TRUE
    ),
    
    outliers_superiores = sum(
      productos_precio_lista > limite_superior,
      na.rm = TRUE
    ),
    
    total_outliers = outliers_inferiores + outliers_superiores,
    
    porcentaje = round(
      total_outliers / observaciones * 100,
      2
    ),
    
    .groups = "drop"
  ) |>
  arrange(desc(porcentaje))

resumen_outliers_detalle

# El criterio IQR identifica una proporción elevada de observaciones
# como valores atípicos en varios productos.
#
# En algunos casos, más del 40% de los precios quedan fuera de los
# límites definidos por Q1 - 1,5*IQR y Q3 + 1,5*IQR.
#
# Esta elevada proporción indica que el criterio IQR resulta demasiado
# restrictivo para estas distribuciones de precios y podría clasificar
# como atípicas diferencias comerciales reales entre cadenas y sucursales.
#
# Por lo tanto, el criterio IQR se mantiene únicamente como herramienta
# exploratoria y no se utiliza para eliminar observaciones.
#
# Para identificar casos realmente extremos se utiliza posteriormente
# un criterio más conservador basado en los percentiles P1 y P99.


# ============================================================
# 5. DETECCION DE VALORES EXTREMOS POR P1 - P99
# ============================================================

base_outliers_percentiles <- base_outliers |>
  group_by(
    producto,
    id_producto
  ) |>
  mutate(
    p01 = quantile(
      productos_precio_lista,
      0.01,
      na.rm = TRUE
    ),
    
    p99 = quantile(
      productos_precio_lista,
      0.99,
      na.rm = TRUE
    ),
    
    es_extremo =
      productos_precio_lista < p01 |
      productos_precio_lista > p99
  ) |>
  ungroup()


#-------------------------------------------------------------
# 5.2 Resumimos: debería producir un número de casos mucho 
# más razonable para inspeccionar.
#-------------------------------------------------------------

resumen_extremos <- base_outliers_percentiles |>
  group_by(
    producto,
    id_producto
  ) |>
  summarise(
    observaciones = n(),
    
    extremos_inferiores = sum(
      productos_precio_lista < p01,
      na.rm = TRUE
    ),
    
    extremos_superiores = sum(
      productos_precio_lista > p99,
      na.rm = TRUE
    ),
    
    total_extremos =
      extremos_inferiores +
      extremos_superiores,
    
    porcentaje_extremos = round(
      total_extremos / observaciones * 100,
      2
    ),
    
    .groups = "drop"
  ) |>
  arrange(desc(porcentaje_extremos))

resumen_extremos
#-------------------------------------------------------------
# 5.3.1 Detectamos cuales son.
#-------------------------------------------------------------


extremos_detectados <- base_outliers_percentiles |>
  filter(es_extremo) |>
  select(
    producto,
    productos_descripcion,
    productos_cantidad_presentacion,
    productos_unidad_medida_presentacion,
    comercio_bandera_nombre,
    sucursales_localidad,
    productos_precio_lista,
    p01,
    p99
  ) |>
  arrange(
    producto,
    productos_precio_lista
  )

View(extremos_detectados)

#-------------------------------------------------------------
# 5.3.2 Guardamos tabla en formato csv. 
#-------------------------------------------------------------

extremos_para_revisar <- extremos_detectados |>
  select(
    producto,
    productos_descripcion,
    comercio_bandera_nombre,
    sucursales_localidad,
    productos_precio_lista,
    p01,
    p99
  )



# El criterio basado en los percentiles P1 y P99 identifica
# únicamente las observaciones ubicadas en los extremos de
# la distribución de precios de cada producto.
#
# Sobre las 40.224 observaciones analizadas se detectaron
# 296 valores extremos, equivalentes aproximadamente al 0,74%
# del total.
#
# De estos casos, 132 corresponden a precios inferiores a P1
# y 164 a precios superiores a P99.
#
# La proporción detectada resulta considerablemente menor que
# la obtenida mediante el criterio IQR, por lo que P1-P99
# permite focalizar el análisis en casos realmente extremos
# sin clasificar como atípicas diferencias habituales de precios.
#
# Por este motivo, se adopta P1-P99 como criterio definitivo
# de detección de valores extremos.

# ------------------------------------------------------------
# 5.4 TRATAMIENTO DE LOS VALORES EXTREMOS
# ------------------------------------------------------------

# Se realizó una revisión de los 296 valores identificados mediante
# el criterio P1-P99, considerando el precio, la descripción del
# producto, la cadena y la repetición de los valores entre sucursales.
#
# La inspección no evidencia errores de carga manifiestos en los
# precios detectados.
#
# Una proporción importante de los valores extremos se repite con
# el mismo precio para un mismo producto y cadena en distintas
# sucursales, lo que resulta compatible con diferencias comerciales,
# promociones o políticas de precios propias de las cadenas.
#
# Por lo tanto, los valores identificados como extremos estadísticos
# se conservan dentro de la base y no se realiza eliminación ni
# imputación de precios.
#
# Esta decisión también resulta consistente con la construcción
# posterior del índice, que utiliza la mediana del precio por
# producto y cadena, una medida robusta frente a observaciones extremas.


# ============================================================
# 6. GRAFICOS INDIVIDUALES DE VALORES EXTREMOS P1 - P99
# ============================================================

# Se genera un gráfico individual para cada producto de la
# canasta definitiva.
#
# Cada gráfico muestra la distribución de precios observados
# y señala visualmente los valores identificados como extremos
# según el criterio P1-P99.
#
# Los valores extremos se resaltan en rojo, mientras que las
# líneas punteadas indican los percentiles P1 y P99.
#
# El objetivo de estos gráficos es facilitar la inspección visual
# de los casos detectados, sin asumir que deban eliminarse
# automáticamente del análisis.


# Obtener la lista de productos
lista_productos <- unique(
  base_outliers_percentiles$producto
)

# Crear una lista para guardar los gráficos también dentro de R
graficos_extremos <- list()


# ============================================================
# GENERAR UN GRAFICO POR PRODUCTO
# ============================================================

for (prod in lista_productos) {
  
  # Filtrar solamente el producto que se está analizando
  datos_prod <- base_outliers_percentiles |>
    filter(producto == prod)
  
  # Obtener P1 y P99 de ese producto
  p1_valor <- unique(datos_prod$p01)[1]
  p99_valor <- unique(datos_prod$p99)[1]
  
  # Preparar texto de las etiquetas
  etiqueta_p1 <- paste0(
    "P1 = $",
    format(
      round(p1_valor, 0),
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE,
      trim = TRUE
    )
  )
  
  etiqueta_p99 <- paste0(
    "P99 = $",
    format(
      round(p99_valor, 0),
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE,
      trim = TRUE
    )
  )
  
  
  # ----------------------------------------------------------
  # CREAR GRAFICO
  # ----------------------------------------------------------
  
  g <- ggplot(
    datos_prod,
    aes(
      x = 1,
      y = productos_precio_lista
    )
  ) +
    
    # Precios normales: gris suave
    geom_jitter(
      data = datos_prod |>
        filter(!es_extremo),
      width = 0.16,
      size = 2,
      alpha = 0.35,
      color = "grey60"
    ) +
    
    # Precios extremos: rojo fuerte y más grandes
    geom_jitter(
      data = datos_prod |>
        filter(es_extremo),
      width = 0.16,
      size = 4,
      alpha = 1,
      color = "#D60000"
    ) +
    
    # Línea P1
    geom_hline(
      yintercept = p1_valor,
      color = "blue",
      linetype = "dashed",
      linewidth = 0.9
    ) +
    
    # Línea P99
    geom_hline(
      yintercept = p99_valor,
      color = "darkorange",
      linetype = "dashed",
      linewidth = 0.9
    ) +
    
    # Etiqueta P1
    annotate(
      "text",
      x = 1.22,
      y = p1_valor,
      label = etiqueta_p1,
      color = "blue",
      hjust = 0,
      size = 4.5
    ) +
    
    # Etiqueta P99
    annotate(
      "text",
      x = 1.22,
      y = p99_valor,
      label = etiqueta_p99,
      color = "darkorange4",
      hjust = 0,
      size = 4.5
    ) +
    
    labs(
      title = paste(
        "Detección de valores extremos:",
        prod
      ),
      subtitle = "Criterio: precios inferiores a P1 o superiores a P99",
      x = NULL,
      y = "Precio de lista ($)",
      caption = "Rojo: valores extremos | Azul: P1 | Naranja: P99"
    ) +
    
    scale_y_continuous(
      labels = scales::label_number(
        big.mark = ".",
        decimal.mark = ","
      )
    ) +
    
    coord_cartesian(
      xlim = c(0.80, 1.42),
      clip = "off"
    ) +
    
    theme_minimal(
      base_size = 14
    ) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 17
      ),
      plot.subtitle = element_text(
        size = 12
      ),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(
        10,
        80,
        10,
        10
      )
    )
  
  
  # Guardar el gráfico dentro de R
  graficos_extremos[[prod]] <- g
  

  
  
  # ----------------------------------------------------------
  # GUARDAR CADA GRAFICO COMO PNG
  # ----------------------------------------------------------
  
  nombre_archivo <- iconv(
    prod,
    to = "ASCII//TRANSLIT"
  )
  
  nombre_archivo <- gsub(
    "[^[:alnum:]]+",
    "_",
    nombre_archivo
  )
  
  ggsave(
    filename = file.path(
      ruta_extremos,
      paste0(nombre_archivo, ".png")
    ),
    plot = g,
    width = 10,
    height = 6,
    dpi = 300,
    bg = "white"
  )
}

# Los gráficos permiten revisar visualmente los valores identificados
# mediante el criterio P1-P99 para cada uno de los productos.
#
# En varios casos, los valores extremos aparecen agrupados en
# determinadas cadenas o sucursales, lo que sugiere que pueden
# corresponder a diferencias comerciales reales y no necesariamente
# a errores de registro.
#
# Por este motivo, la identificación estadística se utiliza como
# herramienta de diagnóstico y revisión.
#
# Los valores extremos se conservan en la base salvo que exista
# evidencia concreta de un error de carga o una inconsistencia
# en la identificación del producto.


# ============================================================
# 7. EXPORTACIÓN DE RESULTADOS
# ============================================================


# ------------------------------------------------------------
# 7.1 EXPORTACIÓN DE TABLAS DE VALORES FALTANTES
# ------------------------------------------------------------

# Resumen general de faltantes y completitud

write_csv(
  cuadro_faltantes,
  file.path(ruta_tablas, "cuadro_faltantes.csv")
)

# Cantidad de faltantes por observación

write_csv(
  completitud_registros,
  file.path(ruta_tablas, "completitud_registros.csv")
)

# Concentración de faltantes por cadena comercial

write_csv(
  faltantes_por_cadena,
  file.path(ruta_tablas, "faltantes_por_cadena.csv")
)


# ------------------------------------------------------------
# 7.2 EXPORTACIÓN DE TABLAS DE OUTLIERS
# ------------------------------------------------------------

# Límites del criterio IQR por producto

write_csv(
  limites_outliers,
  file.path(ruta_tablas, "limites_outliers_iqr.csv")
)

# Detalle de outliers inferiores y superiores por IQR

write_csv(
  resumen_outliers_detalle,
  file.path(ruta_tablas, "resumen_outliers_iqr.csv")
)

# Resumen de valores extremos P1-P99 por producto

write_csv(
  resumen_extremos,
  file.path(ruta_tablas, "resumen_extremos_p1_p99.csv")
)

# Detalle de los valores extremos identificados

write_csv(
  extremos_para_revisar,
  file.path(ruta_tablas, "extremos_para_revisar.csv")
)


# ------------------------------------------------------------
# 7.3 EXPORTACIÓN DE GRÁFICOS DE VALORES FALTANTES
# ------------------------------------------------------------

# Concentración de faltantes de marca

ggsave(
  file.path(ruta_graficos, "faltantes_marca.png"),
  plot = grafico_faltantes_marca,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

# Concentración de faltantes en cantidad de presentación

ggsave(
  file.path(ruta_graficos, "faltantes_cantidad.png"),
  plot = grafico_faltantes_cantidad,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


