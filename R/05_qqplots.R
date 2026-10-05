# =============================================================================
# 05_qqplots.R — Diagnóstico de distribución
# QQ-plots normales, histogramas con densidad y pruebas de normalidad.
# =============================================================================

if (!exists("datos_marcados")) source(here::here("R", "04_outliers.R"))

# --- Figura 4: QQ-plots normales ----------------------------------------------
fig_qq <- ggplot(datos_largos, aes(sample = valor)) +
  stat_qq(size = 0.7, alpha = 0.4, color = "#2E86AB") +
  stat_qq_line(color = "#D1495B", linewidth = 0.8) +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  labs(
    title    = "Graficos cuantil-cuantil contra la distribucion Normal",
    subtitle = "La linea roja une el primer y el tercer cuartil teoricos",
    x = "Cuantiles teoricos", y = "Cuantiles muestrales"
  )

guardar_fig(fig_qq, "fig04_qqplots")

# --- Figura 5: histogramas con densidad empírica y normal de referencia ------
params_norm <- datos_largos |>
  group_by(variable) |>
  summarise(media = mean(valor), desv = sd(valor), .groups = "drop")

fig_hist <- ggplot(datos_largos, aes(x = valor)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 fill = "#2E86AB", alpha = 0.35, color = "white", linewidth = 0.2) +
  geom_density(color = "#3CAE6A", linewidth = 0.9) +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  labs(
    title    = "Histogramas y densidad empirica",
    subtitle = "Linea verde: densidad estimada por kernel",
    x = "Valor medido", y = "Densidad"
  )

guardar_fig(fig_hist, "fig05_histogramas")

# --- Pruebas de normalidad ----------------------------------------------------
# shapiro.test admite entre 3 y 5000 observaciones: si hay mas, se muestrea
# con la semilla del proyecto y se declara en el reporte.
prueba_normalidad <- function(x) {
  n_total <- length(x)
  muestreado <- n_total > 5000
  x_use <- if (muestreado) sample(x, 5000) else x
  sw <- stats::shapiro.test(x_use)
  data.frame(
    n_usado    = length(x_use),
    muestreado = muestreado,
    W          = unname(sw$statistic),
    p_valor    = sw$p.value,
    stringsAsFactors = FALSE
  )
}

set.seed(SEMILLA)
normalidad <- datos_largos |>
  group_by(variable) |>
  group_modify(~prueba_normalidad(.x$valor)) |>
  ungroup() |>
  left_join(
    datos_largos |>
      group_by(variable) |>
      summarise(asimetria = asimetria(valor),
                curtosis  = curtosis(valor), .groups = "drop"),
    by = "variable"
  ) |>
  mutate(
    decision = ifelse(p_valor < 0.05,
                      "Se rechaza normalidad (alfa = 0.05)",
                      "No se rechaza normalidad (alfa = 0.05)"),
    across(c(W, asimetria, curtosis), ~round(.x, 4)),
    p_valor = signif(p_valor, 4)
  )

print(as.data.frame(normalidad))
guardar_tabla(normalidad, "05_pruebas_normalidad")

tabla_md <- knitr::kable(
  normalidad |> select(variable, n_usado, W, p_valor, asimetria, curtosis, decision),
  format = "pipe",
  col.names = c("Variable", "n", "W", "p-valor", "Asimetria", "Curtosis", "Decision")
)
writeLines(tabla_md, here::here("output", "tables", "05_pruebas_normalidad.md"))

message("Diagnostico de distribucion completado.")
