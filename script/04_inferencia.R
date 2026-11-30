# ============================================================
# TP CIENCIA DE DATOS
# 04 - INFERENCIA ESTADISTICA
# ============================================================

# ------------------------------------------------------------
# 1. CARGA DE LA BASE COMUN
# ------------------------------------------------------------

library(tidyverse)

buenos_aires <- readRDS(
  "input/buenos_aires.rds"
)

dim(buenos_aires)

# Carga de las cadenas y canasta seleccionada. 

canasta_inferencia <- readRDS(
  "input/canasta_50_final.rds"
)

cadenas_indice <- readRDS(
  "input/cadenas_top14.rds"
)

# Validación de los archivos cargados

nrow(canasta_inferencia)

n_distinct(canasta_inferencia$`ID producto`)

length(cadenas_indice)

n_distinct(cadenas_indice)

# El objetivo de este análisis es evaluar si existen
# diferencias estadísticamente significativas en los
# precios entre las cadenas comerciales seleccionadas.
#
# Para ello, se utiliza una canasta común de 50 productos
# presentes en las 14 cadenas comerciales analizadas
# de la provincia de Buenos Aires.
#
# Se excluyen las tiendas pertenecientes a estaciones
# de servicio, como Axion Energy y DEHEZA (Shell),
# debido a sus diferencias de formato comercial
# respecto de los supermercados.


# ============================================================
# 2. SELECCIÓN Y DELIMITACIÓN DE LA MUESTRA
# ============================================================

# ------------------------------------------------------------
# 2.1. Preparación de la canasta
# ------------------------------------------------------------

productos_inferencia <- canasta_inferencia |>
  transmute(
    id_producto = as.character(`ID producto`),
    producto = Producto
  )

# ------------------------------------------------------------
# 2.2. Construcción de la base inferencial
# ------------------------------------------------------------

base_inferencia <- buenos_aires |>
  filter(
    comercio_bandera_nombre %in% cadenas_indice
  ) |>
  inner_join(
    productos_inferencia,
    by = "id_producto"
  ) |>
  select(
    id_producto,
    producto,
    comercio_bandera_nombre,
    productos_precio_lista,
    id_comercio,
    id_bandera,
    id_sucursal
  )

# ------------------------------------------------------------
# 2.3. Validación de la muestra de análisis
# ------------------------------------------------------------

dim(base_inferencia)

n_distinct(base_inferencia$id_producto)

n_distinct(base_inferencia$comercio_bandera_nombre)

sum(is.na(base_inferencia$productos_precio_lista))

sum(base_inferencia$productos_precio_lista <= 0)



# ============================================================
# 3. CONSTRUCCIÓN DE MEDIANAS POR PRODUCTO Y CADENA
# ============================================================

# ------------------------------------------------------------
# 3.1. Agrupación por producto y cadena
# ------------------------------------------------------------

medianas_inferencia <- base_inferencia |>
  group_by(
    id_producto,
    producto,
    comercio_bandera_nombre
  ) |>
  summarise(
    precio_mediano = median(productos_precio_lista),
    observaciones = n(),
    .groups = "drop"
  )

# ------------------------------------------------------------
# 3.2. Validación de la base de medianas
# ------------------------------------------------------------

dim(medianas_inferencia)

n_distinct(medianas_inferencia$id_producto)

n_distinct(medianas_inferencia$comercio_bandera_nombre)

sum(medianas_inferencia$observaciones)

# Cantidad de productos por cadena

medianas_inferencia |>
  count(comercio_bandera_nombre)

# Cantidad de cadenas por producto

medianas_inferencia |>
  count(id_producto) |>
  count(n, name = "cantidad_productos")

View(medianas_inferencia)

# Se obtuvo una base equilibrada de 700 combinaciones
# producto-cadena, construida a partir de 40.224
# observaciones de precios.
#
# Cada una de las 14 cadenas comerciales cuenta con
# los mismos 50 productos, permitiendo realizar
# comparaciones sobre una canasta homogénea.
#
# Esta estructura permite aplicar un diseño en bloques,
# considerando a cada producto como un bloque y a cada
# cadena comercial como un grupo de comparación.


# ============================================================
# 4. FORMULACIÓN DE HIPÓTESIS Y PREPARACIÓN DEL MODELO
# ============================================================

# Hipótesis nula (H0):
# No existen diferencias en las medias de los
# logaritmos de los precios medianos entre las cadenas
# comerciales, una vez controlado el efecto del producto.

# Hipótesis alternativa (H1):
# Al menos una cadena presenta una media diferente,
# una vez controlado el efecto del producto.

# Nivel de significación estadística

alpha <- 0.05

# Preparación de las variables

datos_anova <- medianas_inferencia |>
  mutate(
    id_producto = factor(id_producto),
    comercio_bandera_nombre = factor(comercio_bandera_nombre),
    log_precio = log(precio_mediano)
  )

# Validación de las variables

dim(datos_anova)

nlevels(datos_anova$id_producto)

nlevels(datos_anova$comercio_bandera_nombre)

summary(datos_anova$log_precio)

sum(!is.finite(datos_anova$log_precio))

# ============================================================
# 5. ANOVA EN BLOQUES
# ============================================================

# ------------------------------------------------------------
# 5.1. Construcción del modelo
# ------------------------------------------------------------

anova_bloques <- aov(
  log_precio ~ id_producto + comercio_bandera_nombre,
  data = datos_anova
)
# ------------------------------------------------------------
# 5.2. Resultados del ANOVA
# ------------------------------------------------------------

summary(anova_bloques)

# RESULTADOS DEL ANOVA:
#
# Factor producto:
# F = 1706.30; p-valor < 2e-16.
#
# Factor cadena comercial:
# F = 40.63; p-valor < 2e-16.
#
# Los resultados proporcionan evidencia estadística
# contra la hipótesis nula de igualdad entre cadenas,
# una vez controlado el efecto del producto.
#
# La interpretación definitiva queda condicionada
# a la verificación de los supuestos del modelo.
#
# El ANOVA no permite identificar directamente qué
# cadenas difieren entre sí ni determinar la magnitud
# económica de dichas diferencias.


# ============================================================
# 6. VERIFICACIÓN DE LOS SUPUESTOS DEL ANOVA
# ============================================================

# ------------------------------------------------------------
# 6.1. Normalidad de los residuos
# ------------------------------------------------------------

residuos_anova <- residuals(anova_bloques)

# Resumen de los residuos

summary(residuos_anova)

# Evaluación gráfica de la normalidad

grafico_qq_anova <- ggplot(
  data.frame(residuos = residuos_anova),
  aes(sample = residuos)
) +
  stat_qq(size = 1.5, alpha = 0.6) +
  stat_qq_line(color = "red", linewidth = 1) +
  labs(
    title = "Normalidad de los residuos del ANOVA",
    subtitle = "Gráfico Q-Q",
    x = "Cuantiles teóricos",
    y = "Cuantiles observados"
  ) +
  theme_minimal()

print(grafico_qq_anova)

# Test de normalidad de Shapiro-Wilk

shapiro_res <- shapiro.test(residuos_anova)

shapiro_res

# RESULTADOS DEL TEST DE NORMALIDAD:
#
# Test de Shapiro-Wilk:
# W = 0.93383
# P-valor < 2.2e-16
#
# Se rechaza la hipótesis nula de normalidad.
#
# El gráfico Q-Q muestra un buen ajuste en la región
# central de la distribución, pero desviaciones
# pronunciadas en ambos extremos, compatibles con
# la presencia de colas pesadas.
#
# Por lo tanto, el supuesto de normalidad de los
# residuos no se cumple estrictamente.
#
# Se continuará con la evaluación de los restantes
# supuestos y se complementará el análisis mediante
# el test no paramétrico de Friedman.


# ------------------------------------------------------------
# 6.2. HOMOGENEIDAD DE VARIANZAS
# ------------------------------------------------------------

# Incorporación de los residuos del modelo

datos_residuos <- datos_anova |>
  mutate(
    residuo = residuals(anova_bloques),
    valor_ajustado = fitted(anova_bloques)
  )

# Dispersión de los residuos por cadena

varianzas_cadenas <- datos_residuos |>
  group_by(comercio_bandera_nombre) |>
  summarise(
    observaciones = n(),
    varianza = var(residuo),
    desvio_estandar = sd(residuo),
    .groups = "drop"
  ) |>
  arrange(desc(desvio_estandar))

View(varianzas_cadenas)

# Cociente entre el mayor y menor desvío estándar

max(varianzas_cadenas$desvio_estandar) /
  min(varianzas_cadenas$desvio_estandar)

# RESULTADOS DE HOMOGENEIDAD DE VARIANZAS:
#
# La dispersión de los residuos presenta diferencias
# importantes entre las cadenas comerciales.
#
# Maxi registra el mayor desvío estándar residual
# (0.11102), mientras que Hipermercado Carrefour
# presenta el menor (0.02951).
#
# El cociente entre ambos desvíos estándar es 3.76.
#
# La evaluación gráfica y el análisis descriptivo
# sugieren que el supuesto de homogeneidad de
# varianzas resulta cuestionable.
#
# Este resultado constituye un diagnóstico descriptivo
# y no una prueba formal de homogeneidad.

# ------------------------------------------------------------
# GRÁFICO
# ------------------------------------------------------------

grafico_varianzas <- ggplot(
  datos_residuos,
  aes(
    x = reorder(comercio_bandera_nombre, residuo, FUN = sd),
    y = residuo
  )
) +
  geom_boxplot(fill = "lightblue") +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  coord_flip() +
  labs(
    title = "Dispersión de los residuos por cadena",
    subtitle = "ANOVA en bloques - Canasta de 50 productos",
    x = NULL,
    y = "Residuos del modelo"
  ) +
  scale_x_discrete(
    labels = function(x) {
      ifelse(
        x == "Cooperativa Obrera Limitada de Consumo y Vivienda",
        "Coop. Obrera",
        x
      )
    }
  ) +
  theme_minimal()

print(grafico_varianzas)


# ------------------------------------------------------------
# 6.3. INDEPENDENCIA Y ADITIVIDAD DEL MODELO
# ------------------------------------------------------------

# Las sucursales pertenecientes a una misma cadena
# comercial suelen compartir políticas de precios,
# por lo que sus observaciones no necesariamente
# resultan independientes.
#
# Para reducir este problema de pseudorreplicación,
# se utiliza un único precio mediano por cada
# combinación producto-cadena.
#
# De esta manera, las sucursales no se consideran
# unidades independientes dentro del modelo inferencial
# y cada cadena aporta exactamente 50 observaciones.
#
# El diseño en bloques contempla que los mismos
# 50 productos son evaluados en las 14 cadenas,
# controlando las diferencias propias de cada producto.
#
# Sin embargo, esta metodología no garantiza la
# independencia entre productos, dado que pueden
# existir estrategias comerciales y políticas
# de precios compartidas.
#
# El modelo ANOVA supone efectos aditivos del
# producto y de la cadena comercial.
#
# Al disponer de una única observación por combinación
# producto-cadena, no es posible estimar separadamente
# la interacción entre ambos factores y el error residual.
#
# La posible dependencia entre productos constituye
# una limitación tanto del ANOVA como del test de
# Friedman y de las comparaciones post-hoc.
#
# Los resultados deben interpretarse dentro del
# universo de productos y cadenas seleccionados,
# sin establecer relaciones causales.

# ============================================================
# 7. TEST NO PARAMÉTRICO DE FRIEDMAN
# ============================================================

# ------------------------------------------------------------
# 7.1. Formulación de hipótesis
# ------------------------------------------------------------

# H0: No existen diferencias sistemáticas en los
# rangos de precios entre las cadenas comerciales,
# considerando el producto como factor de bloqueo.

# H1: Al menos una cadena presenta diferencias
# sistemáticas en sus rangos de precios.

# Nivel de significación: alpha = 0.05.

friedman_res <- friedman.test(
  precio_mediano ~ comercio_bandera_nombre | id_producto,
  data = datos_anova
)

friedman_res

# ------------------------------------------------------------
# 7.2 Evaluamos la magnitud del efecto.
# ------------------------------------------------------------

n_productos <- nlevels(datos_anova$id_producto)

n_cadenas <- nlevels(datos_anova$comercio_bandera_nombre)

kendall_w <- as.numeric(friedman_res$statistic) /
  (n_productos * (n_cadenas - 1))

kendall_w

# ------------------------------------------------------------
# 7.3 Posicionamiento promedio de las cadenas.
# ------------------------------------------------------------

ranking_friedman <- datos_anova |>
  group_by(id_producto) |>
  mutate(
    rango = rank(precio_mediano, ties.method = "average")
  ) |>
  ungroup() |>
  group_by(comercio_bandera_nombre) |>
  summarise(
    rango_promedio = mean(rango),
    .groups = "drop"
  ) |>
  arrange(rango_promedio)

View(ranking_friedman)

# RESULTADOS DEL TEST DE FRIEDMAN:
#
# Chi-cuadrado = 284.68
# Grados de libertad = 13
# P-valor < 2.2e-16
#
# Se rechaza la hipótesis nula, encontrando evidencia
# de diferencias sistemáticas en los rangos de precios
# entre las cadenas comerciales.
#
# El coeficiente W de Kendall (0.438) indica una
# concordancia intermedia en el posicionamiento
# relativo de las cadenas entre los distintos productos.
#
# Maxi presenta el menor rango promedio (1.69),
# seguido por SuperChangomas (5.55) y Market (5.69).
#
# La Anonima, Jumbo y Disco presentan los rangos
# promedio más elevados.
#
# Los resultados son consistentes con el rechazo
# de la hipótesis nula obtenido mediante el ANOVA
# en bloques, aunque ambos tests evalúan aspectos
# diferentes del posicionamiento de precios.
#
# Las conclusiones se limitan a la canasta y las
# cadenas seleccionadas, considerando la posible
# dependencia entre productos.
#
# Se realizarán comparaciones post-hoc para identificar
# entre qué cadenas existen diferencias significativas.

# ============================================================
# 8. COMPARACIONES MÚLTIPLES POST-HOC
# ============================================================

# ------------------------------------------------------------
# 8.1. Preparación de los datos apareados
# ------------------------------------------------------------

precios_pareados <- datos_anova |>
  select(
    id_producto,
    comercio_bandera_nombre,
    precio_mediano
  ) |>
  pivot_wider(
    names_from = comercio_bandera_nombre,
    values_from = precio_mediano
  ) |>
  arrange(id_producto)

# ------------------------------------------------------------
# 8.2. Comparaciones entre pares de cadenas
# ------------------------------------------------------------

pares_cadenas <- combn(
  names(precios_pareados)[-1],
  2,
  simplify = FALSE
)

tabla_posthoc <- map_dfr(
  pares_cadenas,
  function(par) {
    
    precio_1 <- precios_pareados[[par[1]]]
    precio_2 <- precios_pareados[[par[2]]]
    
    diferencia_log <- log(precio_1 / precio_2)
    
    test <- if (all(diferencia_log == 0)) {
      1
    } else {
      wilcox.test(
        log(precio_1),
        log(precio_2),
        paired = TRUE,
        exact = FALSE
      )$p.value
    }
    
    tibble(
      cadena_1 = par[1],
      cadena_2 = par[2],
      diferencia_pct = 100 * (exp(mean(diferencia_log)) - 1),
      p_valor = test
    )
  }
) |>
  mutate(
    p_ajustado = p.adjust(p_valor, method = "holm"),
    significativo = p_ajustado < alpha
  ) |>
  arrange(p_ajustado)

View(tabla_posthoc)

# ------------------------------------------------------------
# 8.3 Resumen de las comparaciones
# ------------------------------------------------------------

resumen_posthoc <- tabla_posthoc |>
  summarise(
    comparaciones_totales = n(),
    significativas = sum(significativo),
    no_significativas = sum(!significativo),
    porcentaje_significativas = mean(significativo) * 100
  )

resumen_posthoc

# RESULTADOS DE LAS COMPARACIONES POST-HOC:
#
# Se realizaron 91 comparaciones entre pares de cadenas
# mediante el test de Wilcoxon apareado, aplicando la
# corrección de Holm por comparaciones múltiples.
#
# Del total de comparaciones:
# - 48 presentan diferencias significativas (52.7%).
# - 43 no presentan diferencias significativas (47.3%).
#
# Maxi presenta diferencias estadísticamente
# significativas frente a las otras 13 cadenas,
# mostrando un posicionamiento favorable en precios.
#
# SuperChangomas también presenta un posicionamiento
# competitivo frente a diversas cadenas comerciales.
#
# Se identifican pares de cadenas para los cuales
# no existe evidencia estadística suficiente para
# establecer diferencias sistemáticas de precios.
#
# Los resultados complementan el test de Friedman
# y permiten identificar diferencias específicas
# entre las cadenas analizadas.
#
# Las diferencias porcentuales se calculan mediante
# la media geometrica de los cocientes de precios.
#
# La interpretación inferencial queda condicionada
# a la independencia entre productos y a la simetría
# de las diferencias utilizada por el test de Wilcoxon.
#
# Los resultados no deben interpretarse como causales
# ni generalizarse fuera del universo seleccionado.

# ============================================================
# 9. VISUALIZACIONES
# ============================================================

# ------------------------------------------------------------
# 9.1 Ranking de precios según Friedman
# ------------------------------------------------------------

grafico_friedman <- ranking_friedman |>
  mutate(
    cadena = if_else(
      comercio_bandera_nombre ==
        "Cooperativa Obrera Limitada de Consumo y Vivienda",
      "Coop. Obrera",
      as.character(comercio_bandera_nombre)
    )
  ) |>
  ggplot(
    aes(
      x = reorder(cadena, -rango_promedio),
      y = rango_promedio
    )
  ) +
  geom_col(fill = "#457B9D", width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f", rango_promedio)),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 15)
  ) +
  labs(
    title = "Posicionamiento relativo de precios por cadena",
    subtitle = paste0(
      "Canasta común de 50 productos | ",
      "Friedman: p < 0,001 | W de Kendall = 0,438"
    ),
    x = NULL,
    y = "Rango promedio (menor = más económico)",
    caption = "Fuente: Elaboración propia en base a SEPA-Precios."
  ) +
  theme_minimal()

print(grafico_friedman)

# ------------------------------------------------------------
# 9.2 Matriz de significación estadística.
# ------------------------------------------------------------

matriz_posthoc <- bind_rows(
  tabla_posthoc |>
    select(cadena_1, cadena_2, significativo),
  
  tabla_posthoc |>
    select(
      cadena_1 = cadena_2,
      cadena_2 = cadena_1,
      significativo
    )
) |>
  mutate(
    across(
      c(cadena_1, cadena_2),
      ~ if_else(
        .x == "Cooperativa Obrera Limitada de Consumo y Vivienda",
        "Coop. Obrera",
        .x
      )
    )
  )
orden_cadenas <- ranking_friedman |>
  mutate(
    cadena = if_else(
      comercio_bandera_nombre ==
        "Cooperativa Obrera Limitada de Consumo y Vivienda",
      "Coop. Obrera",
      as.character(comercio_bandera_nombre)
    )
  ) |>
  pull(cadena)

matriz_posthoc <- matriz_posthoc |>
  mutate(
    cadena_1 = factor(
      cadena_1,
      levels = orden_cadenas
    ),
    cadena_2 = factor(
      cadena_2,
      levels = rev(orden_cadenas)
    )
  )

grafico_posthoc <- ggplot(
  matriz_posthoc,
  aes(
    x = cadena_1,
    y = cadena_2,
    fill = significativo
  )
) +
  geom_tile(color = "white") +
  scale_fill_manual(
    values = c(
      "TRUE" = "#457B9D",
      "FALSE" = "#E5E7EB"
    ),
    labels = c(
      "TRUE" = "Significativa",
      "FALSE" = "No significativa"
    )
  ) +
  coord_equal() +
  labs(
    title = "Diferencias estadísticas de precios entre cadenas",
    subtitle = "Wilcoxon apareado con corrección de Holm",
    x = NULL,
    y = NULL,
    fill = "Diferencia",
    caption = "Fuente: Elaboración propia en base a SEPA-Precios."
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid = element_blank(),
    legend.position = "bottom"
  )

print(grafico_posthoc)

# ============================================================
# 10. EXPORTACIÓN E INTERPRETACIÓN DE RESULTADOS
# ============================================================

# ------------------------------------------------------------
# 10.0. CREACIÓN DE CARPETAS DE EXPORTACIÓN
# ------------------------------------------------------------

ruta_tablas <- "output/tablas/tablas_inferencia"

ruta_graficos <- "output/graficos/graficos_inferencia"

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
# 10.1. PREPARACIÓN DE TABLAS ESTADÍSTICAS
# ------------------------------------------------------------

# Resultados del ANOVA en bloques

tabla_anova <- as.data.frame(
  summary(anova_bloques)[[1]]
) |>
  tibble::rownames_to_column("factor") |>
  mutate(
    factor = str_trim(factor)
  )


# Resultados del test de Shapiro-Wilk

tabla_shapiro <- tibble(
  test = "Shapiro-Wilk",
  estadistico_W = as.numeric(shapiro_res$statistic),
  p_valor = shapiro_res$p.value,
  alpha = alpha,
  rechaza_H0 = shapiro_res$p.value < alpha
)


# Resultados del test de Friedman

tabla_friedman <- tibble(
  test = "Friedman",
  productos = n_productos,
  cadenas = n_cadenas,
  chi_cuadrado = as.numeric(friedman_res$statistic),
  grados_libertad = as.numeric(friedman_res$parameter),
  p_valor = friedman_res$p.value,
  kendall_w = kendall_w,
  alpha = alpha,
  rechaza_H0 = friedman_res$p.value < alpha
)


# ------------------------------------------------------------
# 10.2. EXPORTACIÓN DE TABLAS
# ------------------------------------------------------------

# Medianas por producto y cadena

write_csv(
  medianas_inferencia,
  file.path(ruta_tablas, "medianas_producto_cadena.csv")
)

# Resultados del ANOVA

write_csv(
  tabla_anova,
  file.path(ruta_tablas, "resultados_anova.csv")
)

# Resultados del test de normalidad

write_csv(
  tabla_shapiro,
  file.path(ruta_tablas, "resultados_shapiro_wilk.csv")
)

# Dispersión de los residuos por cadena

write_csv(
  varianzas_cadenas,
  file.path(ruta_tablas, "varianzas_cadenas.csv")
)

# Resultados del test de Friedman

write_csv(
  tabla_friedman,
  file.path(ruta_tablas, "resultados_friedman.csv")
)

# Ranking de precios según Friedman

write_csv(
  ranking_friedman,
  file.path(ruta_tablas, "ranking_friedman.csv")
)

# Comparaciones múltiples post-hoc

write_csv(
  tabla_posthoc,
  file.path(ruta_tablas, "comparaciones_posthoc.csv")
)

# Resumen de las comparaciones post-hoc

write_csv(
  resumen_posthoc,
  file.path(ruta_tablas, "resumen_posthoc.csv")
)


# ------------------------------------------------------------
# 10.3. EXPORTACIÓN DE GRÁFICOS
# ------------------------------------------------------------

# Normalidad de los residuos

ggsave(
  file.path(ruta_graficos, "normalidad_anova.png"),
  plot = grafico_qq_anova,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Dispersión de los residuos por cadena

ggsave(
  file.path(ruta_graficos, "varianzas_anova.png"),
  plot = grafico_varianzas,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

# Ranking de precios según Friedman

ggsave(
  file.path(ruta_graficos, "ranking_friedman.png"),
  plot = grafico_friedman,
  width = 10,
  height = 7,
  dpi = 300,
  bg = "white"
)

# Matriz de significación estadística

ggsave(
  file.path(ruta_graficos, "matriz_posthoc.png"),
  plot = grafico_posthoc,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white"
)

# ------------------------------------------------------------
# 10.5. CONCLUSIONES DEL ANÁLISIS INFERENCIAL
# ------------------------------------------------------------

# El análisis inferencial se realizó sobre una canasta
# homogénea de 50 productos y 14 cadenas comerciales
# de la provincia de Buenos Aires.
#
# A partir de 40.224 observaciones originales se
# construyeron 700 combinaciones producto-cadena,
# utilizando la mediana como precio representativo.
#
# El ANOVA en bloques permitió controlar las diferencias
# de precios propias de cada producto.
#
# Se obtuvo un estadístico F de 40.63 para el factor
# cadena comercial, con un p-valor inferior a 2e-16.
#
# Sin embargo, la evaluación de los residuos evidenció
# desviaciones de normalidad y diferencias importantes
# en su dispersión entre cadenas.
#
# Por este motivo, se complementó el análisis mediante
# el test no paramétrico de Friedman, respetando el
# apareamiento de los productos.
#
# El test de Friedman presentó un estadístico de 284.68,
# con 13 grados de libertad y un p-valor inferior
# a 2.2e-16.
#
# El coeficiente W de Kendall de 0.438 indica una
# concordancia intermedia en el posicionamiento
# relativo de precios entre cadenas.
#
# Las comparaciones post-hoc mediante Wilcoxon apareado
# con corrección de Holm identificaron 48 diferencias
# estadísticamente significativas sobre 91 comparaciones
# posibles, representando el 52.7% del total.
#
# Maxi presenta el posicionamiento de precios más
# favorable y diferencias significativas frente a
# las restantes 13 cadenas comerciales.
#
# SuperChangomas también presenta un posicionamiento
# competitivo, mientras que Disco, Jumbo y La Anonima
# registran los rangos promedio más elevados.
#
# Estos resultados aportan evidencia complementaria
# para el posterior análisis del índice de precios
# relativos y del índice compuesto de competitividad.
#
# Las conclusiones se circunscriben a los productos
# y cadenas seleccionados. La selección no aleatoria
# de la canasta y la posible dependencia entre
# productos constituyen limitaciones del análisis.
#
# No se establecen relaciones causales.