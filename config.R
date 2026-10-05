# =============================================================================
# config.R — Parámetros centrales del proyecto
# Estadística Aplicada al Análisis de Datos de Sistemas Electrónicos (ING-2603)
# Avance 1: EDA y detección de outliers
#
# ESTE ES EL ÚNICO ARCHIVO QUE DEBES EDITAR PARA CAMBIAR DE DATASET.
# Todos los scripts de R/ leen sus parámetros desde aquí.
# =============================================================================

# --- 1. Archivo de datos ------------------------------------------------------
# Coloca el CSV descargado en data/raw/ y escribe aquí su nombre exacto.
ARCHIVO_CSV <- "ai4i2020.csv"

# Separador de campos: "," para CSV estándar, ";" para CSV europeo/Excel-ES
SEPARADOR <- ","

# Separador decimal: "." o ","
DECIMAL <- "."

# --- 2. Identidad del sistema evaluado ---------------------------------------
SISTEMA <- list(
  nombre    = "Fresadora industrial instrumentada (AI4I 2020)",
  fuente    = "UCI Machine Learning Repository, dataset id 601",
  url       = "https://archive.ics.uci.edu/dataset/601/ai4i+2020+predictive+maintenance+dataset",
  doi       = "10.24432/C5HS5C",
  licencia  = "CC BY 4.0",
  fecha_desc = "2026-09-11"
)

# --- 3. Variables de análisis -------------------------------------------------
# Nombres TAL COMO APARECEN EN EL CSV ORIGINAL. El script 02 los normaliza
# después a snake_case, pero aquí se escriben como vienen.
VARS_NUM <- c(
  "Air temperature [K]",
  "Process temperature [K]",
  "Rotational speed [rpm]",
  "Torque [Nm]",
  "Tool wear [min]"
)

VAR_CAT <- "Type"

# Columnas identificadoras a excluir del análisis estadístico
VARS_ID <- c("UDI", "Product ID")

# --- 4. Ficha de trazabilidad y metadatos ------------------------------------
# Esta tabla alimenta directamente la sección 2 del reporte.
# Edítala cuando cambies de dataset.
FICHA_METADATOS <- data.frame(
  variable = c(
    "Air temperature [K]",
    "Process temperature [K]",
    "Rotational speed [rpm]",
    "Torque [Nm]",
    "Tool wear [min]",
    "Type"
  ),
  descripcion = c(
    "Temperatura del aire ambiente en la celda de maquinado",
    "Temperatura del proceso en la zona de corte",
    "Velocidad angular del husillo",
    "Par aplicado en el husillo",
    "Tiempo acumulado de uso de la herramienta de corte",
    "Variante de calidad del producto procesado"
  ),
  unidad = c("K", "K", "rpm", "N*m", "min", "adimensional"),
  tipo = c("Continua", "Continua", "Continua", "Continua", "Continua", "Categorica nominal"),
  rango_nominal = c(
    "295.3 - 304.5 K",
    "305.7 - 313.8 K",
    "1168 - 2886 rpm",
    "3.8 - 76.6 N*m",
    "0 - 253 min",
    "L / M / H"
  ),
  condiciones_adquisicion = c(
    "Muestreo por ciclo de maquinado; sensor de temperatura ambiente de la celda",
    "Termopar en zona de corte; misma base temporal que temperatura de aire",
    "Encoder del husillo; potencia nominal de referencia 2860 W",
    "Sensor de par del husillo; sin valores negativos por construccion",
    "Contador acumulado de minutos por herramienta, se reinicia al cambiarla",
    "Etiqueta asignada en la orden de produccion (L=baja, M=media, H=alta)"
  ),
  stringsAsFactors = FALSE
)

# --- 5. Parámetros de análisis ------------------------------------------------
K_RIC     <- 1.5     # Factor de la regla de Tukey (1.5 = valla interna)
K_RIC_EXT <- 3.0     # Valla externa: outliers extremos
UMBRAL_Z  <- 3.0     # Umbral de puntaje z para contraste
SEMILLA   <- 2026    # Semilla para cualquier muestreo (reproducibilidad)

# --- 6. Estética de figuras ---------------------------------------------------
PALETA <- c("#2E86AB", "#E1A100", "#A23B72", "#3CAE6A", "#D1495B", "#6C5CE7")
ANCHO_FIG  <- 9      # pulgadas
ALTO_FIG   <- 6      # pulgadas
DPI_FIG    <- 300
