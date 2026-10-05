# =============================================================================
# 03_descriptivos.R — Estadística descriptiva
# Genera la tabla resumen exigida en la seccion 3 del reporte:
# media, mediana, desviacion estandar, RIC y CV.
# =============================================================================

if (!exists("datos_limpios")) source(here::here("R", "02_depuracion.R"))

# --- Tabla resumen global -----------------------------------------------------
resumen <- datos_limpios |>
  select(all_of(VARS_NUM_L)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
  group_by(variable) |>
  summarise(
    n        = dplyr::n(),
    minimo   = min(valor),
    q1       = quantile(valor, 0.25, type = 7),
    mediana  = median(valor),
    media    = mean(valor),
    q3       = quantile(valor, 0.75, type = 7),
    maximo   = max(valor),
    desv_est = sd(valor),
    ric      = q3 - q1,
    cv_pct   = cv_pct(valor),
    asimetria = asimetria(valor),
    curtosis  = curtosis(valor),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric) & !all_of("n"), ~round(.x, 3)))

print(as.data.frame(resumen))
guardar_tabla(resumen, "03_resumen_descriptivo")

# --- Tabla resumen desagregada por la variable categórica --------------------
resumen_por_grupo <- datos_limpios |>
  select(all_of(c(VARS_NUM_L, VAR_CAT_L))) |>
  pivot_longer(all_of(VARS_NUM_L), names_to = "variable", values_to = "valor") |>
  group_by(variable, grupo = .data[[VAR_CAT_L]]) |>
  summarise(
    n        = dplyr::n(),
    media    = mean(valor),
    mediana  = median(valor),
    desv_est = sd(valor),
    ric      = IQR(valor, type = 7),
    cv_pct   = cv_pct(valor),
    .groups  = "drop"
  ) |>
  mutate(across(where(is.numeric) & !all_of("n"), ~round(.x, 3)))

guardar_tabla(resumen_por_grupo, "03_resumen_por_grupo")

# --- Frecuencias de la variable categórica ------------------------------------
frec_cat <- datos_limpios |>
  count(.data[[VAR_CAT_L]], name = "frecuencia") |>
  mutate(porcentaje = round(100 * frecuencia / sum(frecuencia), 2))

names(frec_cat)[1] <- "categoria"
print(as.data.frame(frec_cat))
guardar_tabla(frec_cat, "03_frecuencias_categoricas")

# --- Tabla en formato markdown, lista para pegar en el reporte ---------------
tabla_md <- knitr::kable(
  resumen |> select(variable, n, media, mediana, desv_est, ric, cv_pct),
  format = "pipe",
  col.names = c("Variable", "n", "Media", "Mediana", "Desv. est.", "RIC", "CV (%)")
)
writeLines(tabla_md, here::here("output", "tables", "03_resumen_descriptivo.md"))

message("Descriptivos completados.")
