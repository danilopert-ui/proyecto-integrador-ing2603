# =============================================================================
# 04_outliers.R — Identificación y manejo de valores atípicos
# Regla de Tukey (1.5 x RIC y 3.0 x RIC) + contraste con puntaje z.
# Genera los boxplots de la seccion 4 del reporte.
# =============================================================================

if (!exists("datos_limpios")) source(here::here("R", "03_descriptivos.R"))

datos_largos <- datos_limpios |>
  select(all_of(c(VARS_NUM_L, VAR_CAT_L))) |>
  pivot_longer(all_of(VARS_NUM_L), names_to = "variable", values_to = "valor")

# --- Tabla de vallas de Tukey por variable ------------------------------------
vallas <- datos_largos |>
  group_by(variable) |>
  summarise(
    q1  = quantile(valor, 0.25, type = 7),
    q3  = quantile(valor, 0.75, type = 7),
    ric = q3 - q1,
    valla_inf     = q1 - K_RIC * ric,
    valla_sup     = q3 + K_RIC * ric,
    valla_inf_ext = q1 - K_RIC_EXT * ric,
    valla_sup_ext = q3 + K_RIC_EXT * ric,
    .groups = "drop"
  )

# --- Marcado de atípicos ------------------------------------------------------
datos_marcados <- datos_largos |>
  group_by(variable) |>
  mutate(
    z            = puntaje_z(valor),
    atipico_ric  = es_outlier_tukey(valor, k = K_RIC),
    extremo_ric  = es_outlier_tukey(valor, k = K_RIC_EXT),
    atipico_z    = abs(z) > UMBRAL_Z
  ) |>
  ungroup()

# --- Conteo comparativo de criterios ------------------------------------------
conteo_outliers <- datos_marcados |>
  group_by(variable) |>
  summarise(
    n             = dplyr::n(),
    n_atipicos    = sum(atipico_ric),
    pct_atipicos  = round(100 * mean(atipico_ric), 2),
    n_extremos    = sum(extremo_ric),
    n_por_z       = sum(atipico_z),
    coinciden     = sum(atipico_ric & atipico_z),
    .groups = "drop"
  ) |>
  left_join(vallas |> select(variable, ric, valla_inf, valla_sup), by = "variable") |>
  mutate(across(where(is.numeric) & !all_of(c("n", "n_atipicos", "n_extremos",
                                              "n_por_z", "coinciden")),
                ~round(.x, 3)))

print(as.data.frame(conteo_outliers))
guardar_tabla(conteo_outliers, "04_conteo_outliers")

# --- Listado de los registros atípicos (para justificacion tecnica) ----------
listado_atipicos <- datos_marcados |>
  filter(atipico_ric) |>
  mutate(
    tipo = case_when(
      extremo_ric ~ "Extremo (>3.0 RIC)",
      TRUE        ~ "Leve (1.5-3.0 RIC)"
    ),
    valor = round(valor, 3),
    z     = round(z, 3)
  ) |>
  select(variable, categoria = all_of(VAR_CAT_L), valor, z, tipo) |>
  arrange(variable, desc(abs(z)))

guardar_tabla(listado_atipicos, "04_listado_atipicos")

# --- Figura 1: boxplot por variable (paneles con escala libre) ---------------
fig_box <- ggplot(datos_marcados, aes(x = variable, y = valor)) +
  geom_boxplot(
    outlier.shape = 21, outlier.size = 1.8,
    outlier.fill = "#D1495B", outlier.alpha = 0.55,
    fill = "#2E86AB", alpha = 0.25, width = 0.45, coef = K_RIC
  ) +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  labs(
    title    = "Distribucion y valores atipicos por variable",
    subtitle = sprintf("Regla de Tukey con k = %.1f x RIC | %s", K_RIC, SISTEMA$nombre),
    x = NULL, y = "Valor medido"
  ) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())

guardar_fig(fig_box, "fig01_boxplot_variables")

# --- Figura 2: boxplot desagregado por la variable categórica ----------------
fig_box_cat <- ggplot(datos_marcados,
                      aes(x = .data[[VAR_CAT_L]], y = valor,
                          fill = .data[[VAR_CAT_L]])) +
  geom_boxplot(outlier.shape = 21, outlier.size = 1.6,
               outlier.alpha = 0.5, alpha = 0.7, coef = K_RIC) +
  facet_wrap(~variable, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = PALETA) +
  labs(
    title    = "Valores atipicos segmentados por categoria",
    subtitle = sprintf("Variable categorica: %s", VAR_CAT_L),
    x = NULL, y = "Valor medido", fill = VAR_CAT_L
  )

guardar_fig(fig_box_cat, "fig02_boxplot_por_categoria")

# --- Figura 3: dispersión con vallas marcadas --------------------------------
fig_vallas <- datos_marcados |>
  group_by(variable) |>
  mutate(indice = row_number()) |>
  ungroup() |>
  ggplot(aes(x = indice, y = valor)) +
  geom_point(aes(color = atipico_ric), size = 0.7, alpha = 0.5) +
  geom_hline(data = vallas, aes(yintercept = valla_inf),
             linetype = "dashed", color = "#D1495B") +
  geom_hline(data = vallas, aes(yintercept = valla_sup),
             linetype = "dashed", color = "#D1495B") +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  scale_color_manual(values = c("FALSE" = "#2E86AB", "TRUE" = "#D1495B"),
                     labels = c("Dentro de vallas", "Atipico")) +
  labs(
    title    = "Lecturas respecto a las vallas internas de Tukey",
    subtitle = "Lineas punteadas: Q1 - 1.5 RIC y Q3 + 1.5 RIC",
    x = "Indice de registro", y = "Valor medido", color = NULL
  )

guardar_fig(fig_vallas, "fig03_vallas_tukey")

# --- Escenario alternativo: dataset sin atípicos (NO se usa por defecto) -----
# Se genera solo como respaldo para comparar el efecto de eliminarlos.
indice_atipico <- datos_limpios |>
  mutate(across(all_of(VARS_NUM_L), ~es_outlier_tukey(.x, k = K_RIC),
                .names = "out_{.col}")) |>
  mutate(algun_atipico = if_any(starts_with("out_"), ~.x))

datos_sin_atipicos <- indice_atipico |>
  filter(!algun_atipico) |>
  select(-starts_with("out_"), -algun_atipico)

comparacion <- bind_rows(
  datos_limpios |> select(all_of(VARS_NUM_L)) |>
    pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
    group_by(variable) |>
    summarise(escenario = "Conservando atipicos",
              media = mean(valor), mediana = median(valor),
              desv_est = sd(valor), cv_pct = cv_pct(valor), .groups = "drop"),
  datos_sin_atipicos |> select(all_of(VARS_NUM_L)) |>
    pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
    group_by(variable) |>
    summarise(escenario = "Eliminando atipicos",
              media = mean(valor), mediana = median(valor),
              desv_est = sd(valor), cv_pct = cv_pct(valor), .groups = "drop")
) |>
  mutate(across(where(is.numeric), ~round(.x, 3))) |>
  arrange(variable, escenario)

guardar_tabla(comparacion, "04_comparacion_escenarios")
saveRDS(datos_sin_atipicos, here::here("data", "processed", "datos_sin_atipicos.rds"))

message(sprintf("Outliers: %d registros con al menos un atipico de %d (%.2f%%)",
                sum(indice_atipico$algun_atipico), nrow(datos_limpios),
                100 * mean(indice_atipico$algun_atipico)))
message("DECISION POR DEFECTO: se CONSERVAN los atipicos. Ver justificacion en el reporte.")
