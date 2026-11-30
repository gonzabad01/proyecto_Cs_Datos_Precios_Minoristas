# ============================================================
# TP CIENCIA DE DATOS
# 06 - GRÁFICOS EXPLORATORIO Y COMUNICATIVO
# ============================================================


library(tidyverse)
library(ggtext)
library(showtext)
library(ggrepel)
library(scales)

# ============================================================
# CARGA DE BASES
# ============================================================

base_candidatos <- readRDS(
  "input/base_candidatos.rds"
)

precios_cadena_producto <- readRDS(
  "input/precios_cadena_producto.rds"
)

indice_compuesto_comercial <- readRDS(
  "input/indice_compuesto_comercial.rds"
)

# ============================================================
# CONFIGURACIÓN GENERAL
# ============================================================

# Fuente común para ambos gráficos

fuente_datos <- paste0(
  "Fuente: elaboración propia en base a Precios Minoristas SEPA, ",
  "Ministerio de Economía de la Nación.\n",
  "Datos pertenecientes a la Provincia de Buenos Aires"
)

# Carpeta de exportación

ruta_graficos <- "output/graficos/graficos_exploratorio_comunicativo_final"

dir.create(
  ruta_graficos,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 1. TIPOGRAFIAS
# ============================================================

fuentes_ok <- tryCatch({
  
  font_add_google(
    "Playfair Display",
    "playfair",
    regular.wt = 600,
    bold.wt = 700
  )
  
  font_add_google(
    "Lato",
    "lato",
    regular.wt = 400,
    bold.wt = 700
  )
  
  TRUE
  
}, error = function(e) FALSE)


fuente_titulo <- if (fuentes_ok) "playfair" else "serif"
fuente_texto  <- if (fuentes_ok) "lato" else "sans"

showtext_auto()
showtext_opts(dpi = 96)


# ============================================================
# 2. COLORES
# ============================================================

color_precio     <- "#173F5F"   # azul oscuro
color_variedad   <- "#D97904"   # naranja
color_equilibrio <- "#2C8465"   # verde petróleo

gris_puntos <- "#E8E8E8"
gris_borde  <- "#D4D4D4"
gris_texto  <- "#707070"


# ============================================================
# 3. PREPARAR BASE
# ============================================================

base_scatter <- indice_compuesto_comercial |>
  
  mutate(
    
    cadena = case_when(
      
      comercio_bandera_nombre ==
        "Cooperativa Obrera Limitada de Consumo y Vivienda" ~
        "Coop. Obrera",
      
      comercio_bandera_nombre ==
        "Hipermercado Carrefour" ~
        "Carrefour",
      
      comercio_bandera_nombre ==
        "Supermercados DIA" ~
        "DIA",
      
      TRUE ~ comercio_bandera_nombre
    ),
    
    
    destacado = case_when(
      
      cadena == "Maxi" ~
        "Maxi",
      
      cadena == "Carrefour" ~
        "Carrefour",
      
      cadena == "SuperChangomas" ~
        "SuperChangomas",
      
      TRUE ~
        "Resto"
    )
    
  ) |>
  
  select(
    cadena,
    precio_norm,
    surtido_norm,
    destacado
  )


# ============================================================
# 4. ETIQUETAS DE RECOMENDACION
# ============================================================

etiquetas_recomendacion <- tibble(
  
  x = c(
    31,
    43,
    74
  ),
  
  y = c(
    97,
    70,
    28
  ),
  
  etiqueta = c(
    
    "Tu mejor opción si priorizás\nel surtido de productos",
    
    "Una alternativa que combina\nprecio y amplia variedad",
    
    "Tu mejor opción si buscás\nel precio más bajo"
    
  ),
  
  tipo = c(
    "Variedad",
    "Equilibrio",
    "Precio"
  )
  
)


# ============================================================
# GRAFICO COMUNICATIVO 
# ============================================================


# ------------------------------------------------------------
# 1. COLORES
# ------------------------------------------------------------

color_precio     <- "#173F5F"
color_variedad   <- "#D97904"
color_equilibrio <- "#2C8465"

gris_puntos  <- "#E7E7E7"
gris_borde   <- "#D2D2D2"
gris_texto   <- "#666666"
gris_caption <- "#8A8A8A"
gris_ejes    <- "#6C6C6C"
gris_corte   <- "#D3D3D3"


# ------------------------------------------------------------
# 2. IDENTIFICAR CADENAS DESTACADAS
# ------------------------------------------------------------

base_scatter <- base_scatter |>
  mutate(
    destacado = case_when(
      cadena == "Maxi" ~ "Maxi",
      cadena == "Carrefour" ~ "Carrefour",
      cadena == "SuperChangomas" ~ "SuperChangomas",
      TRUE ~ "Resto"
    )
  )


# ============================================================
# 3. GRAFICO
# ============================================================

grafico_final <- ggplot(
  base_scatter,
  aes(
    x = precio_norm,
    y = surtido_norm
  )
) +
  
  # ----------------------------------------------------------
# LINEAS DE REFERENCIA EN 50
# ----------------------------------------------------------

geom_vline(
  xintercept = 50,
  linetype = "dashed",
  linewidth = 0.45,
  color = gris_corte
) +
  
  geom_hline(
    yintercept = 50,
    linetype = "dashed",
    linewidth = 0.45,
    color = gris_corte
  ) +
  
  
  # ----------------------------------------------------------
# RESTO DE LAS CADENAS
# ----------------------------------------------------------

geom_point(
  data = base_scatter |>
    filter(destacado == "Resto"),
  
  shape = 21,
  size = 4.4,
  
  fill = gris_puntos,
  color = gris_borde,
  
  stroke = 0.5
) +
  
  
  # ----------------------------------------------------------
# CARREFOUR
# ----------------------------------------------------------

geom_point(
  data = base_scatter |>
    filter(cadena == "Carrefour"),
  
  shape = 21,
  size = 5,
  
  fill = color_variedad,
  color = "white",
  
  stroke = 0.9
) +
  
  geom_text(
    data = base_scatter |>
      filter(cadena == "Carrefour"),
    
    aes(label = cadena),
    
    nudge_x = -2,
    nudge_y = -0.5,
    
    hjust = 1,
    
    family = fuente_texto,
    fontface = "bold",
    size = 3.7,
    
    color = color_variedad
  ) +
  
  
  # ----------------------------------------------------------
# SUPERCHANGOMAS
# ----------------------------------------------------------

geom_point(
  data = base_scatter |>
    filter(cadena == "SuperChangomas"),
  
  shape = 21,
  size = 5,
  
  fill = color_equilibrio,
  color = "white",
  
  stroke = 0.9
) +
  
  geom_text(
    data = base_scatter |>
      filter(cadena == "SuperChangomas"),
    
    aes(label = cadena),
    
    nudge_x = -7,
    nudge_y = -4,
    
    hjust = 0,
    
    family = fuente_texto,
    fontface = "bold",
    size = 3.7,
    
    color = color_equilibrio
  ) +
  
  
  # ----------------------------------------------------------
# MAXI
# ----------------------------------------------------------

geom_point(
  data = base_scatter |>
    filter(cadena == "Maxi"),
  
  shape = 21,
  size = 5,
  
  fill = color_precio,
  color = "white",
  
  stroke = 0.9
) +
  
  geom_text(
    data = base_scatter |>
      filter(cadena == "Maxi"),
    
    aes(label = cadena),
    
    nudge_x = -3.5,
    nudge_y = 0.1,
    
    hjust = 1,
    
    family = fuente_texto,
    fontface = "bold",
    size = 3.7,
    
    color = color_precio
  ) +
  
  
  # ==========================================================
# 4. CAJAS DE RECOMENDACION
# ==========================================================

# Carrefour
geom_label(
  data = tibble(
    x = 44,
    y = 100,
    texto = "Tu mejor opción si priorizás\nel surtido de productos"
  ),
  
  aes(
    x = x,
    y = y,
    label = texto
  ),
  
  inherit.aes = FALSE,
  
  family = fuente_texto,
  fontface = "bold",
  
  size = 3.0,
  
  color = color_variedad,
  
  fill = scales::alpha(
    color_variedad,
    0.07
  ),
  
  linewidth = 0.45,
  
  label.padding = unit(
    0.24,
    "lines"
  ),
  
  label.r = unit(
    0.12,
    "lines"
  )
) +
  
  
  # SuperChangomas
  geom_label(
    data = tibble(
      x = 38,
      y = 78,
      texto = "Una alternativa que combina\nprecio y amplia variedad"
    ),
    
    aes(
      x = x,
      y = y,
      label = texto
    ),
    
    inherit.aes = FALSE,
    
    family = fuente_texto,
    fontface = "bold",
    size = 3.0,
    
    color = color_equilibrio,
    fill = scales::alpha(color_equilibrio, 0.07),
    
    linewidth = 0.45,
    
    label.padding = unit(0.24, "lines"),
    label.r = unit(0.12, "lines")
  ) +
  
  
  # Maxi
  geom_label(
    data = tibble(
      x = 90,
      y = 41,
      texto = "Tu mejor opción si buscás\nel precio más bajo"
    ),
    
    aes(
      x = x,
      y = y,
      label = texto
    ),
    
    inherit.aes = FALSE,
    
    family = fuente_texto,
    fontface = "bold",
    size = 3.0,
    
    color = color_precio,
    fill = scales::alpha(color_precio, 0.07),
    
    linewidth = 0.45,
    
    label.padding = unit(0.24, "lines"),
    label.r = unit(0.12, "lines")
  ) +
  
  
  # ==========================================================
# 5. EJES
# ==========================================================

scale_x_continuous(
  limits = c(0, 105),
  breaks = seq(
    0,
    100,
    20
  ),
  labels = scales::label_number(
    accuracy = 1,
    decimal.mark = ","
  ),
  expand = expansion(
    mult = c(0, 0)
  )
) +
  
  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(
      0,
      100,
      20
    ),
    labels = scales::label_number(
      accuracy = 1,
      decimal.mark = ","
    ),
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  
  
  # ==========================================================
# 6. TITULO, BAJADA Y FUENTE
# ==========================================================

labs(
  
  title = paste0(
    
    "¿Cuál es tu prioridad a la hora de hacer las compras:<br>",
    
    "<span style='color:",
    color_precio,
    "'><b>mejor precio</b></span>, ",
    
    "<span style='color:",
    color_variedad,
    "'><b>mayor variedad de productos</b></span> o ",
    
    "<span style='color:",
    color_equilibrio,
    "'><b>un equilibrio entre ambos</b></span>?"
    
  ),
  
  
  subtitle = paste0(
    "Las cadenas se posicionan de manera diferente segun lo que priorice el consumidor. ",
    "Maxi se destaca por sus precios bajos,\n",
    "Carrefour por su surtido de productos y SuperChangomas aparece como la alternativa que combina ambas dimensiones."
  ),
  
  
  x =
    "Competitividad en precios (índice 0–100)",
  
  y =
    "Variedad de productos (índice 0–100)",
  
  
  caption = paste0(
    
    "Índices normalizados de 0 a 100. Valores más altos indican un mejor desempeño relativo. ",
    "Las líneas punteadas marcan el valor 50 en cada dimensión.\n",
    
    "Fuente: elaboración propia en base a Precios Minoristas SEPA, Ministerio de Economía de la Nación.\n",
    "Datos pertenecientes a la Provincia de Buenos Aires"
    
  )
) +
  
  
  # ==========================================================
# 7. ESTETICA TIPO OWID
# ==========================================================

theme_minimal(
  base_size = 11,
  base_family = fuente_texto
) +
  
  theme(
    
    # --------------------------------------------------------
    # ALINEACION GENERAL
    # --------------------------------------------------------
    
    plot.title.position =
      "plot",
    
    plot.caption.position =
      "plot",
    
    
    # --------------------------------------------------------
    # TITULO PRINCIPAL
    # --------------------------------------------------------
    
    plot.title =
      ggtext::element_markdown(
        
        family = fuente_titulo,
        
        size = 21,
        
        face = "bold",
        
        color = "#303030",
        
        lineheight = 1.02,
        
        hjust = 0,
        
        margin = margin(
          t = 0,
          r = 0,
          b = 6,
          l = 0
        )
        
      ),
    
    
    # --------------------------------------------------------
    # BAJADA
    # --------------------------------------------------------
    
    plot.subtitle = element_text(
      family = fuente_texto,
      size = 11.5,
      color = gris_texto,
      lineheight = 1.08,
      hjust = 0,
      margin = margin(
        t = 0,
        r = 0,
        b = 18,
        l = 0
      )
    ),
    
    
    # --------------------------------------------------------
    # TITULOS DE LOS EJES
    # --------------------------------------------------------
    
    axis.title.x =
      element_text(
        
        family = fuente_texto,
        
        size = 11.5,
        
        face = "bold",
        
        color = "#454545",
        
        margin = margin(
          t = 10
        )
        
      ),
    
    axis.title.y =
      element_text(
        
        family = fuente_texto,
        
        size = 11.5,
        
        face = "bold",
        
        color = "#454545",
        
        margin = margin(
          r = 10
        )
        
      ),
    
    
    # --------------------------------------------------------
    # NUMEROS DE LOS EJES
    # --------------------------------------------------------
    
    axis.text =
      element_text(
        
        family = fuente_texto,
        
        size = 9,
        
        color = "#737373"
        
      ),
    
    
    # --------------------------------------------------------
    # EJES SOLIDOS
    # --------------------------------------------------------
    
    axis.line.x =
      element_line(
        
        color = gris_ejes,
        
        linewidth = 0.65
        
      ),
    
    axis.line.y =
      element_line(
        
        color = gris_ejes,
        
        linewidth = 0.65
        
      ),
    
    axis.ticks =
      element_line(
        
        color = gris_ejes,
        
        linewidth = 0.35
        
      ),
    
    axis.ticks.length =
      unit(
        3.5,
        "pt"
      ),
    
    
    # --------------------------------------------------------
    # SIN GRILLA GENERAL
    # --------------------------------------------------------
    
    panel.grid.major =
      element_blank(),
    
    panel.grid.minor =
      element_blank(),
    
    
    # --------------------------------------------------------
    # SIN LEYENDA
    # --------------------------------------------------------
    
    legend.position =
      "none",
    
    
    # --------------------------------------------------------
    # CAPTION
    # --------------------------------------------------------
    
    plot.caption = element_text(
      family = fuente_texto,
      size = 7.3,
      color = gris_caption,
      hjust = 0,
      lineheight = 1.15,
      margin = margin(
        t = 12,
        b = 4
      )
    ),
    
    
    # --------------------------------------------------------
    # FONDO
    # --------------------------------------------------------
    
    plot.background =
      element_rect(
        
        fill = "white",
        
        color = NA
        
      ),
    
    panel.background =
      element_rect(
        
        fill = "white",
        
        color = NA
        
      ),
    
    
    # --------------------------------------------------------
    # MARGENES
    # --------------------------------------------------------
    
    plot.margin = margin(
      t = 9,
      r = 10,
      b = 18,
      l = 9
    )
  )


# ============================================================
# 8. MOSTRAR
# ============================================================

grafico_final

# ============================================================
# EXPORTACION FINAL
# ============================================================

showtext_opts(dpi = 300)

ggsave(
  filename = file.path(
    ruta_graficos,
    "grafico_comunicativo.jpg"
  ),
  plot = grafico_final,
  width = 25.5,
  height = 18,
  units = "cm",
  dpi = 300,
  bg = "white"
)

showtext_opts(dpi = 96)


# ============================================================
# GRÁFICO EXPLORATORIO
# HETEROGENEIDAD DE PRECIOS POR SUCURSAL
# ============================================================

# ------------------------------------------------------------
# 1. SELECCIÓN DE PRODUCTOS
# ------------------------------------------------------------

productos_exploratorio <- c(
  "7792180001665", # Aceite Cañuelas
  "7791120031557", # Arroz Ala
  "8445291082212", # Café Dolca
  "7790895000997", # Coca-Cola
  "7790070336118", # Fideos Lucchetti
  "7790070562258", # Harina Favorita
  "7790742363008", # Leche La Serenísima
  "7792710000182"  # Yerba Amanda
)

# ------------------------------------------------------------
# 2. CONSTRUCCIÓN DE LA BASE EXPLORATORIA
# ------------------------------------------------------------

base_exploratoria <- base_candidatos |>
  filter(
    id_producto %in% productos_exploratorio
  ) |>
  left_join(
    precios_cadena_producto |>
      select(
        id_producto,
        comercio_bandera_nombre,
        precio_referencia
      ),
    by = c(
      "id_producto",
      "comercio_bandera_nombre"
    ),
    relationship = "many-to-one"
  ) |>
  mutate(
    indice_sucursal =
      (productos_precio_lista / precio_referencia) * 100
  )


# ------------------------------------------------------------
# 3. PREPARACIÓN DE ETIQUETAS DEL GRÁFICO
# ------------------------------------------------------------

base_exploratoria <- base_exploratoria |>
  mutate(
    cadena_grafico = recode(
      comercio_bandera_nombre,
      "Cooperativa Obrera Limitada de Consumo y Vivienda" = "Coop. Obrera",
      "Hipermercado Carrefour" = "Carrefour",
      "Supermercados DIA" = "DIA"
    ),
    
    producto_grafico = factor(
      producto,
      levels = sort(unique(producto))
    )
  )

# Validación de las etiquetas

unique(base_exploratoria$cadena_grafico)

levels(base_exploratoria$producto_grafico)


# ------------------------------------------------------------
# 4. GRÁFICO EXPLORATORIO
# ------------------------------------------------------------

grafico_exploratorio <- ggplot(
  base_exploratoria,
  aes(
    x = reorder(
      cadena_grafico,
      indice_sucursal,
      FUN = median
    ),
    y = indice_sucursal
  )
) +
  
  # Geometría
  
  geom_boxplot(
    fill = "#DCEAF5",
    color = "#1F4E79",
    outlier.shape = 21,
    outlier.size = 1,
    alpha = 0.8,
    outlier.alpha = 0.4
  ) +
  
  # Línea de referencia
  
  geom_hline(
    yintercept = 100,
    linetype = "dashed",
    color = "orange",
    linewidth = 0.7
  ) +
  
  # Distribución de los ocho productos
  
  facet_wrap(
    ~ producto_grafico,
    ncol = 2
  ) +
  
  # Rango visual común
  
  coord_flip(
    ylim = c(70, 130)
  ) +
  
  scale_y_continuous(
    breaks = seq(70, 130, 15),
    labels = label_number(
      accuracy = 1,
      big.mark = ".",
      decimal.mark = ","
    )
  ) +
  
  # Título, subtítulo y fuente
  
  labs(
    title = "Heterogeneidad de precios entre sucursales de una misma cadena",
    
    subtitle = paste0(
      "Base 100 = precio de referencia de cada producto, calculado a partir de los precios representativos de las 14 cadenas.",
      "<br>Escala visual acotada entre 70 y 130."
    ),
    
    x = NULL,
    
    y = "Índice de precios relativos",
    
    caption = fuente_datos
  ) +
  
  # Estética general
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "none",
    
    plot.title.position = "plot",
    
    plot.title = element_markdown(
      face = "bold",
      size = 13,
      hjust = 0.5,
      margin = margin(b = 6)
    ),
    
    plot.subtitle = element_markdown(
      size = 10,
      hjust = 0.5,
      lineheight = 1.2,
      margin = margin(b = 12)
    ),
    
    strip.text = element_text(
      face = "bold",
      hjust = 0.5,
      size = 9
    ),
    
    axis.text.y = element_text(size = 8),
    
    axis.text.x = element_text(size = 9),
    
    axis.title.x = element_text(size = 11),
    
    plot.caption.position = "plot",
    
    plot.caption = element_text(
      family = fuente_texto,
      size = 7.3,
      color = "#8A8A8A",
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 12, b = 4)
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.spacing = unit(1, "lines")
  )
plot.margin = margin(
  t = 15,
  r = 15,
  b = 15,
  l = 15
)

print(grafico_exploratorio)

# INTERPRETACIÓN DEL GRÁFICO EXPLORATORIO:
#
# Se observan diferencias de precios tanto entre
# cadenas comerciales como entre sucursales de
# una misma cadena.
#
# En numerosas combinaciones producto-cadena,
# los boxplots presentan una dispersión reducida
# o nula, consistente con la existencia de
# políticas de precios compartidas entre sucursales.
#
# Maxi presenta un posicionamiento favorable
# en los ocho productos seleccionados, con
# medianas inferiores al precio de referencia.
#
# La heterogeneidad de precios varía según
# el producto y la cadena comercial analizada.
#
# Estos resultados complementan el análisis
# inferencial y el índice de precios relativos.
#
# La selección de ocho productos tiene fines
# exploratorios y no representa necesariamente
# el comportamiento de toda la canasta.
#
# La escala visual se encuentra acotada entre
# 70 y 130, sin excluir observaciones del
# cálculo de los boxplots.

# ------------------------------------------------------------
# 6. EXPORTACIÓN DEL GRÁFICO EXPLORATORIO
# ------------------------------------------------------------

showtext_opts(dpi = 300)

ggsave(
  filename = file.path(
    ruta_graficos,
    "grafico_exploratorio.jpg"
  ),
  plot = grafico_exploratorio,
  width = 30,
  height = 32,
  units = "cm",
  dpi = 300,
  bg = "white"
)




