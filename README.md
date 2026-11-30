---

# **Competitividad Comercial entre Cadenas de Supermercados de la Provincia de Buenos Aires**

---

**Universidad de Buenos Aires** - **Facultad de Ciencias Económicas**

**Materia:** Ciencia de Datos para Economía y Negocios

**Profesor:** Nicolás Sidicaro

**Período académico:** Segundo cuatrimestre de 2026

**Integrante:** Abad, Gonzalo — Registro: 904456

----

## **Objetivo e hipótesis de trabajo**


### Objetivo general

Analizar los precios minoristas de las cadenas de supermercados de la provincia de Buenos Aires, a partir de una canasta homogénea de 50 productos presentes en 14 cadenas comerciales, con el propósito de identificar diferencias de precios y evaluar su posicionamiento competitivo en términos de precio, surtido y presencia comercial.

### Hipótesis de trabajo

Existen diferencias sistemáticas y estadísticamente significativas en los precios de un mismo producto entre las distintas cadenas de supermercados analizadas.


---

## **Base de datos utilizada**

- **Fuente:** Precios Claros - Minoristas (SEPA).
- **Organismo:** Ministerio de Economía de la Nación Argentina.
- **Dataset original:** [Sistema Electrónico de Publicidad de Precios Argentinos (SEPA)](https://datos.produccion.gob.ar/dataset/sepa-precios).
- **Periodicidad:** diaria.
- **Período de referencia:** 16 de septiembre de 2026, identificado a partir de las fechas de actualización registradas en la base utilizada.
- **Alcance geográfico:** provincia de Buenos Aires.
- **Unidad de observación:** producto por sucursal.

La base contiene información sobre precios minoristas, productos, marcas, comercios y sucursales.

A partir de la integración, limpieza y filtrado de los archivos originales, se obtuvieron las siguientes bases:

| Característica | Descripción |
|---|---|
| Base | Precios Minoristas - PBA |
| Observaciones | 5.375.964 |
| Variables totales | 41 |
| Variables principales de análisis | 7 |
| Productos | 72.083 |
| Cadenas comerciales | 20 |
| Sucursales | 958 |

---

## **Análisis realizado**

1. **Limpieza y preparación de los datos.** Integración de las bases originales de productos, comercios y sucursales, filtrado geográfico de la provincia de Buenos Aires, adecuación de los tipos de variables y eliminación de registros con precios inválidos.
2. **Análisis descriptivo.** Caracterización de la estructura comercial de las cadenas, distribución geográfica de las sucursales, amplitud del surtido y distribución de precios. Construcción de una canasta homogénea de 50 productos presentes en las 14 cadenas seleccionadas.
3. **Análisis de valores faltantes y extremos.** Evaluación de la completitud de los datos y detección de valores extremos mediante el rango intercuartílico (IQR) y los percentiles P1 y P99. Revisión de los valores detectados y evaluación de su tratamiento.
4. **Inferencia estadística.** Construcción de 700 combinaciones producto-cadena mediante la mediana de los precios observados. Aplicación de ANOVA en bloques, evaluación de sus supuestos y posterior implementación del test no paramétrico de Friedman. Comparaciones múltiples mediante el test de Wilcoxon apareado con corrección de Holm.
5. **Construcción de índices**. Elaboración de un **índice de precios relativos** mediante la media geométrica de los cocientes de precios de los productos seleccionados, con el objetivo de comparar el posicionamiento económico de las cadenas comerciales. Y de un **Índice Compuesto de Competitividad Comercial** basado en tres dimensiones: precio, surtido y presencia, complementado con análisis de robustez y sensibilidad frente a diferentes escenarios metodológicos y de ponderación.
6. **Visualización de resultados.** Elaboración de gráficos exploratorios y comunicativos que permitan identificar patrones, diferencias de precios y perfiles de competitividad comercial.

---

## **Estructura del repositorio**

```
proyecto_Cs_Datos_Precios_Minoristas/
├── raw/
│   └── miercoles/
├── auxiliar/
├── input/
│   ├── buenos_aires.rds
│   ├── cadenas_top14.rds
│   ├── canasta_50_final.rds
│   ├── base_candidatos.rds
│   ├── precios_cadena_producto.rds
│   └── indice_compuesto_comercial.rds
├── output/
│   ├── tablas/
│   │   ├── tablas_descriptivas/
│   │   ├── tablas_faltantes_outliers/
│   │   ├── tablas_inferencia/
│   │   └── tablas_indice/
│   └── graficos/
│       ├── graficos_descriptivas/
│       ├── graficos_faltantes_outliers/
│       │   └── graficos_extremos_p1_p99/
│       ├── graficos_inferencia/
│       ├── graficos_indice/
│       └── graficos_exploratorio_comunicativo_final/
├── script/
│   ├── 01_limpieza.R
│   ├── 02_descriptivas.R
│   ├── 03_faltantes_outliers.R
│   ├── 04_inferencia.R
│   ├── 05_indice.R
│   └── 06_graficos.R
├── utils/
└── README.md
```

---

## **Instrucciones de reproducción**

### Descarga del repositorio

Debido al tamaño de las bases de datos originales y procesadas,
el repositorio utiliza Git LFS (Large File Storage).

Para descargar el proyecto completo, se requiere tener
instalados Git y Git LFS, y contar con acceso al repositorio.

```bash
git lfs install
git clone https://github.com/gonzabad01/proyecto_Cs_Datos_Precios_Minoristas.git
cd proyecto_Cs_Datos_Precios_Minoristas
git lfs pull
```

Una vez descargado el repositorio, abrir el archivo `.Rproj`
en RStudio y seguir las instrucciones de ejecución.

### Paquetes necesarios

Para ejecutar el proyecto se requiere tener instalado R y los siguientes paquetes:

```r
install.packages(c(
  "tidyverse",
  "ggtext",
  "showtext",
  "ggrepel",
  "scales"
))
```

### Orden de ejecución

Los scripts deben ejecutarse desde la carpeta raíz del proyecto, respetando el siguiente orden. Para reproducir el análisis desde el inicio, los archivos originales del relevamiento deben estar disponibles en `raw/miercoles/`.

| Script | Descripción | Archivos generados |
|---|---|---|
| `01_limpieza.R` | Integración, limpieza y filtrado de las bases originales. | `buenos_aires.rds` |
| `02_descriptivas.R` | Análisis descriptivo y selección de la canasta definitiva y las cadenas comerciales. | `canasta_50_final.rds`, `cadenas_top14.rds`, 14 tablas y 5 gráficos. |
| `03_faltantes_outliers.R` | Análisis de valores faltantes y detección de valores extremos. | 7 tablas y 52 gráficos. |
| `04_inferencia.R` | ANOVA en bloques, test de Friedman y test de Wilcoxon apareado con corrección de Holm para comparaciones múltiples post-hoc. | 8 tablas y 4 gráficos. |
| `05_indice.R` | Construcción del índice de precios relativos y del Índice Compuesto de Competitividad Comercial. Análisis de robustez y sensibilidad. | `base_candidatos.rds`, `precios_cadena_producto.rds`, `indice_compuesto_comercial.rds`, 16 tablas y 6 gráficos. |
| `06_graficos.R` | Elaboración de las visualizaciones finales del trabajo. | `grafico_exploratorio.jpg` y `grafico_comunicativo.jpg`. |

### Ejecución completa

```r
source("script/01_limpieza.R")
source("script/02_descriptivas.R")
source("script/03_faltantes_outliers.R")
source("script/04_inferencia.R")
source("script/05_indice.R")
source("script/06_graficos.R")
```

Las bases procesadas se generan en la carpeta `input/`, mientras que las tablas y los gráficos se almacenan en las correspondientes subcarpetas de `output/`.

---

## **Conclusiones principales**

*El análisis realizado permite encontrar evidencia estadísticamente significativa de diferencias en los precios de un mismo producto entre las distintas cadenas de supermercados analizadas, respaldando la hipótesis de investigación planteada.*

*El test de Friedman y las comparaciones múltiples mediante el test de Wilcoxon apareado con corrección de Holm permitieron identificar diferencias significativas en 48 de las 91 comparaciones realizadas entre cadenas comerciales (52,7%).*

*El índice de precios relativos identifica a Maxi como la cadena con el posicionamiento de precios más favorable dentro de la canasta analizada.*

*Por su parte, el Índice Compuesto de Competitividad Comercial permite identificar diferentes perfiles competitivos. Maxi se destaca por su posicionamiento en precios, Carrefour por la amplitud de su surtido y SuperChangomas como la mejor alternativa que combina precios competitivos con una amplia oferta de productos.*

*Los resultados muestran que la competitividad comercial no depende exclusivamente del precio, sino también del surtido, la presencia comercial y la importancia relativa asignada a cada dimensión.*

*El análisis de sensibilidad evidencia la importancia de los criterios de ponderación en la construcción del índice compuesto.*

*Las conclusiones se limitan a los productos, las cadenas comerciales, el alcance geográfico y el período analizado, sin establecer relaciones causales ni generalizaciones fuera de dicho universo.*
