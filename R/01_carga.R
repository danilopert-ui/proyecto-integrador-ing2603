# =============================================================================
# 01_carga.R — Lectura del conjunto de datos crudo
# Entrada : data/raw/<ARCHIVO_CSV>
# Salida  : objeto `datos_crudos` en memoria + bitácora en output/tables/
# =============================================================================

source(here::here("R", "00_setup.R"))

ruta_csv <- here::here("data", "raw", ARCHIVO_CSV)

if (!file.exists(ruta_csv)) {
  stop(
    "No se encontro el archivo:\n  ", ruta_csv,
    "\nDescarga el CSV desde:\n  ", SISTEMA$url,
    "\ny coloca el archivo en data/raw/ .",
    call. = FALSE
  )
}

datos_crudos <- readr::read_delim(
  ruta_csv,
  delim = SEPARADOR,
  locale = readr::locale(decimal_mark = DECIMAL),
  show_col_types = FALSE
)

# --- Verificación de los requisitos mínimos de la práctica -------------------
n_reg  <- nrow(datos_crudos)
n_num  <- sum(vapply(datos_crudos, is.numeric, logical(1)))
n_cat  <- sum(vapply(datos_crudos, function(x) is.character(x) || is.factor(x), logical(1)))

cat("\n--- Verificacion de requisitos -------------------------------\n")
cat(sprintf("Registros            : %d  (minimo 100)   -> %s\n",
            n_reg, ifelse(n_reg >= 100, "OK", "NO CUMPLE")))
cat(sprintf("Columnas numericas   : %d  (minimo 3)     -> %s\n",
            n_num, ifelse(n_num >= 3, "OK", "NO CUMPLE")))
cat(sprintf("Columnas categoricas : %d  (minimo 1)     -> %s\n",
            n_cat, ifelse(n_cat >= 1, "OK", "NO CUMPLE")))
cat("--------------------------------------------------------------\n\n")

# --- Bitácora de la carga -----------------------------------------------------
bitacora <- data.frame(
  campo = c("archivo", "fuente", "url", "doi", "licencia", "fecha_descarga",
            "fecha_lectura", "registros", "columnas", "sesion_R"),
  valor = c(
    ARCHIVO_CSV, SISTEMA$fuente, SISTEMA$url, SISTEMA$doi, SISTEMA$licencia,
    SISTEMA$fecha_desc, format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    as.character(n_reg), as.character(ncol(datos_crudos)),
    paste(R.version$major, R.version$minor, sep = ".")
  ),
  stringsAsFactors = FALSE
)

guardar_tabla(bitacora, "01_bitacora_carga")

glimpse(datos_crudos)
