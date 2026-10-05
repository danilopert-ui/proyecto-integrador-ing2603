# =============================================================================
# 02_depuracion.R — Limpieza y estructuración del conjunto de datos
# Entrada : `datos_crudos` (de 01_carga.R)
# Salida  : data/processed/datos_limpios.rds y .csv
# =============================================================================

if (!exists("datos_crudos")) source(here::here("R", "01_carga.R"))

# --- Diccionario nombre original -> nombre limpio -----------------------------
# limpiar_nombres() asegura snake_case sin acentos ni corchetes (ver 00_setup.R).
nombres_originales <- names(datos_crudos)
nombres_limpios    <- limpiar_nombres(nombres_originales)

diccionario <- data.frame(
  nombre_original = nombres_originales,
  nombre_limpio   = nombres_limpios,
  stringsAsFactors = FALSE
)
guardar_tabla(diccionario, "02_diccionario_variables")

# Traduce los nombres declarados en config.R a su versión limpia
limpiar_ref <- function(v) {
  idx <- match(v, diccionario$nombre_original)
  ifelse(is.na(idx), limpiar_nombres(v), diccionario$nombre_limpio[idx])
}

VARS_NUM_L <- limpiar_ref(VARS_NUM)
VAR_CAT_L  <- limpiar_ref(VAR_CAT)
VARS_ID_L  <- limpiar_ref(VARS_ID)

datos <- datos_crudos
names(datos) <- nombres_limpios

# --- Verificación de que las variables declaradas existen --------------------
faltan <- setdiff(c(VARS_NUM_L, VAR_CAT_L), names(datos))
if (length(faltan) > 0) {
  stop("Estas variables declaradas en config.R no existen en el CSV: ",
       paste(faltan, collapse = ", "),
       "\nColumnas disponibles: ", paste(names(datos), collapse = ", "),
       call. = FALSE)
}

# --- Reporte de calidad ANTES de depurar --------------------------------------
calidad <- datos |>
  summarise(across(everything(), list(
    n_na        = ~sum(is.na(.x)),
    pct_na      = ~round(100 * mean(is.na(.x)), 3),
    n_distintos = ~dplyr::n_distinct(.x)
  ))) |>
  pivot_longer(everything(),
               names_to = c("variable", ".value"),
               names_pattern = "^(.*)_(n_na|pct_na|n_distintos)$")

guardar_tabla(calidad, "02_calidad_datos")

n_duplicados <- sum(duplicated(datos |> select(-any_of(VARS_ID_L))))
message("Filas duplicadas (ignorando identificadores): ", n_duplicados)

# --- Depuración ---------------------------------------------------------------
datos_limpios <- datos |>
  # 1. Tipos correctos: la categórica pasa a factor
  mutate(across(all_of(VAR_CAT_L), as.factor)) |>
  mutate(across(all_of(VARS_NUM_L), as.numeric)) |>
  # 2. Se descartan registros sin dato en las variables de análisis.
  #    Con 0 faltantes esta linea no elimina nada, pero deja el criterio explicito.
  filter(if_all(all_of(c(VARS_NUM_L, VAR_CAT_L)), ~ !is.na(.x))) |>
  # 3. Se eliminan duplicados exactos de medicion
  distinct(across(-any_of(VARS_ID_L)), .keep_all = TRUE)

n_perdidos <- nrow(datos) - nrow(datos_limpios)
message(sprintf("Registros iniciales: %d | finales: %d | descartados: %d (%.2f%%)",
                nrow(datos), nrow(datos_limpios), n_perdidos,
                100 * n_perdidos / nrow(datos)))

# --- Persistencia -------------------------------------------------------------
saveRDS(datos_limpios, here::here("data", "processed", "datos_limpios.rds"))
readr::write_csv(datos_limpios, here::here("data", "processed", "datos_limpios.csv"))

message("Depuracion completada. Objeto disponible: datos_limpios")
