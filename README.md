# Avance 1 — Análisis Exploratorio de Datos y Detección de Outliers

**Materia:** Estadística Aplicada al Análisis de Datos de Sistemas Electrónicos (ING-2603)
**Departamento:** Ingeniería Mecatrónica — Instituto Tecnológico Superior de la Región de los Llanos (TecNM)
**Docente:** M.C. Jesús Leonel Arce Valdez
**Integrantes:** _(completar)_
**Fecha:** _(completar)_

---

## 1. Qué hace este proyecto

Carga un conjunto de datos de monitoreo de un sistema electrónico, lo depura y produce
de forma reproducible:

- Ficha de trazabilidad y metadatos de cada variable
- Tabla descriptiva con media, mediana, desviación estándar, RIC y coeficiente de variación
- Detección de valores atípicos por la regla de Tukey (1.5 × RIC y 3.0 × RIC), contrastada con puntaje z
- Boxplots y gráficos de vallas en ggplot2
- Contraste de los atípicos contra las variables físicas derivadas y las fallas registradas
- QQ-plots normales, histogramas y pruebas de normalidad

Todas las salidas se escriben en `output/`. Ningún resultado se produce a mano.

## 2. Cómo reproducirlo

1. Descargar el CSV del dataset y colocarlo en `data/raw/` sin modificarlo.
   Por defecto se espera `ai4i2020.csv` (ver `data/raw/LEEME.txt`).
2. Abrir `avance1-eda.Rproj` en RStudio. Esto fija el directorio de trabajo;
   por eso todas las rutas usan `here::here()` y no rutas absolutas.
3. En la consola de R:

```r
source("R/run_all.R")
```

La primera ejecución instala los paquetes faltantes (`readr`, `dplyr`, `tidyr`,
`ggplot2`, `here`, `knitr`). El proceso escribe
las figuras en `output/figs/` y las tablas en `output/tables/`.

### Para usar otro dataset

Editar únicamente `config.R`: el nombre del archivo, los nombres de las
variables numéricas y de la categórica, y la tabla `FICHA_METADATOS`.
Los scripts validan que las variables declaradas existan y detienen la
ejecución con un mensaje claro si no coinciden.

## 3. Estructura

```
avance1-eda/
├── avance1-eda.Rproj          Proyecto de RStudio (fija el directorio raíz)
├── README.md                  Este archivo
├── config.R                   Único punto de configuración
├── .gitignore
├── data/
│   ├── raw/                   Datos originales, solo lectura
│   └── processed/             Datos depurados generados por los scripts
├── R/
│   ├── 00_setup.R             Paquetes, tema gráfico y funciones auxiliares
│   ├── 01_carga.R             Lectura del CSV y verificación de requisitos
│   ├── 02_depuracion.R        Nombres, tipos, faltantes y duplicados
│   ├── 03_descriptivos.R      Tabla resumen (media, mediana, sd, RIC, CV)
│   ├── 04_outliers.R          Regla 1.5 × RIC, puntaje z y boxplots
│   ├── 05_qqplots.R           QQ-plots y pruebas de normalidad
│   ├── 06_validacion_fisica.R Contraste de atípicos contra fallas del sistema
│   └── run_all.R              Ejecuta toda la canalización en orden
├── output/
│   ├── figs/                  Figuras PNG a 300 dpi
│   └── tables/                Tablas CSV y Markdown
└── docs/
    ├── ficha_metadatos.md     Ficha de trazabilidad en texto
    └── reporte_avance1.docx   Reporte de avance (5 páginas)
```

## 4. Garantías de reproducibilidad

| Mecanismo | Dónde |
|---|---|
| Directorio raíz independiente de la máquina | `.Rproj` + `here::here()` |
| Semilla fija para todo muestreo | `SEMILLA` en `config.R` |
| Datos crudos nunca se sobrescriben | `data/raw/` solo se lee |
| Parámetros en un solo archivo | `config.R` |
| Versión de R y de paquetes registrada | `output/tables/99_sessionInfo.txt` |
| Bitácora de origen del dataset | `output/tables/01_bitacora_carga.csv` |

Para fijar también las versiones exactas de los paquetes:

```r
install.packages("renv")
renv::init()
renv::snapshot()
```

Esto genera `renv.lock`, que debe incluirse en el .zip de entrega.

## 5. Salidas generadas

**Tablas** — `output/tables/`

| Archivo | Contenido |
|---|---|
| `01_bitacora_carga.csv` | Origen, licencia, fecha y tamaño del dataset |
| `02_diccionario_variables.csv` | Nombre original ↔ nombre normalizado |
| `02_calidad_datos.csv` | Faltantes y valores distintos por columna |
| `03_resumen_descriptivo.csv/.md` | Tabla principal del reporte |
| `03_resumen_por_grupo.csv` | Descriptivos desagregados por categoría |
| `03_frecuencias_categoricas.csv` | Distribución de la variable categórica |
| `04_conteo_outliers.csv` | Vallas, conteos por RIC y por z |
| `04_listado_atipicos.csv` | Registros atípicos con su puntaje z |
| `04_comparacion_escenarios.csv` | Efecto de conservar vs. eliminar atípicos |
| `05_pruebas_normalidad.csv/.md` | Shapiro-Wilk, asimetría y curtosis |
| `06_umbrales_falla_deducidos.csv` | Reglas físicas deducidas vs. etiquetas de falla |
| `06_atipicos_vs_fallas.csv` | Tasa de falla dentro y fuera de los atípicos |
| `06_umbrales_falla_deducidos.csv` | Reglas físicas de falla deducidas de los datos |
| `06_atipicos_vs_fallas.csv` | Tasa de falla dentro y fuera del conjunto atípico |
| `99_sessionInfo.txt` | Entorno de ejecución |

**Figuras** — `output/figs/`

| Archivo | Contenido |
|---|---|
| `fig01_boxplot_variables.png` | Boxplots por variable |
| `fig02_boxplot_por_categoria.png` | Boxplots segmentados por la categórica |
| `fig03_vallas_tukey.png` | Lecturas contra las vallas internas |
| `fig04_qqplots.png` | QQ-plots normales |
| `fig05_histogramas.png` | Histogramas con densidad empírica |
| `fig06_par_vs_velocidad.png` | Relación par–velocidad con atípicos resaltados |
| `fig06_par_vs_velocidad.png` | Par contra velocidad con atípicos resaltados |
