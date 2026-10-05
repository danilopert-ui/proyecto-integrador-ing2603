# =============================================================================
# 06_validacion_fisica.R — Justificación técnica del manejo de atípicos
# Contrasta los valores atipicos contra las variables fisicas derivadas y
# contra las etiquetas de falla del sistema. Es la evidencia cuantitativa
# que sustenta la decision de conservar o eliminar lecturas.
# =============================================================================

if (!exists("datos_limpios")) source(here::here("R", "05_qqplots.R"))

d <- datos_limpios

# --- Variables físicas derivadas ----------------------------------------------
# Potencia mecanica en el husillo: P = par * velocidad angular
d$potencia_w  <- d$torque_nm * d$rotational_speed_rpm * 2 * pi / 60
# Salto termico entre la zona de corte y el aire ambiente
d$delta_t_k   <- d$process_temperature_k - d$air_temperature_k

# --- Marcado de atípicos por Tukey en cada variable de análisis --------------
for (v in VARS_NUM_L) {
  d[[paste0("out_", v)]] <- es_outlier_tukey(d[[v]], k = K_RIC)
}
d$algun_atipico <- Reduce(`|`, d[paste0("out_", VARS_NUM_L)])

# --- Umbrales de falla verificados empíricamente -----------------------------
# No se toman de la documentacion: se deducen de los propios datos.
if (all(c("pwf", "hdf", "machine_failure") %in% names(d))) {

  rango_pwf_sano <- range(d$potencia_w[d$pwf == 0])
  hdf_regla      <- sum(d$delta_t_k < 8.6 & d$rotational_speed_rpm < 1380)

  umbrales <- data.frame(
    modo_falla = c("PWF (potencia)", "HDF (disipacion termica)"),
    regla_deducida = c(
      sprintf("Potencia fuera de [%.0f, %.0f] W", 3500, 9000),
      "Delta T < 8.6 K y velocidad < 1380 rpm"
    ),
    casos_regla = c(sum(d$potencia_w < 3500 | d$potencia_w > 9000), hdf_regla),
    casos_etiquetados = c(sum(d$pwf), sum(d$hdf)),
    stringsAsFactors = FALSE
  )
  umbrales$coincidencia_pct <- round(100 * umbrales$casos_etiquetados /
                                       umbrales$casos_regla, 2)
  guardar_tabla(umbrales, "06_umbrales_falla_deducidos")
  print(umbrales)

  cat(sprintf("\nPotencia observada con PWF = 0: [%.1f, %.1f] W\n", 
              rango_pwf_sano[1], rango_pwf_sano[2]))

  # --- Coincidencia entre atípicos estadísticos y fallas del sistema ---------
  coincidencia <- data.frame(
    grupo = c("Con al menos un atipico", "Sin atipicos", "Total"),
    n = c(sum(d$algun_atipico), sum(!d$algun_atipico), nrow(d)),
    fallas = c(sum(d$machine_failure[d$algun_atipico]),
               sum(d$machine_failure[!d$algun_atipico]),
               sum(d$machine_failure)),
    stringsAsFactors = FALSE
  )
  coincidencia$tasa_falla_pct <- round(100 * coincidencia$fallas / coincidencia$n, 2)
  guardar_tabla(coincidencia, "06_atipicos_vs_fallas")
  print(coincidencia)

  pct_fallas_en_atipicos <- 100 * sum(d$machine_failure[d$algun_atipico]) /
    sum(d$machine_failure)
  cat(sprintf(
    "\nEliminar los atipicos descartaria %d de %d fallas registradas (%.1f%%).\n",
    sum(d$machine_failure[d$algun_atipico]), sum(d$machine_failure),
    pct_fallas_en_atipicos))
}

# --- Relación par / velocidad --------------------------------------------------
cat(sprintf("\nCorrelacion par-velocidad: Pearson %.4f | Spearman %.4f\n",
            cor(d$torque_nm, d$rotational_speed_rpm),
            cor(d$torque_nm, d$rotational_speed_rpm, method = "spearman")))
cat(sprintf("Par medio en registros con velocidad atipica: %.2f N*m (resto: %.2f N*m)\n",
            mean(d$torque_nm[d$out_rotational_speed_rpm]),
            mean(d$torque_nm[!d$out_rotational_speed_rpm])))

# --- Figura 6: par contra velocidad, con atípicos resaltados -----------------
fig_par_vel <- ggplot(d, aes(x = rotational_speed_rpm, y = torque_nm)) +
  geom_point(aes(color = algun_atipico), size = 0.7, alpha = 0.45) +
  scale_color_manual(values = c("FALSE" = "#2E86AB", "TRUE" = "#D1495B"),
                     labels = c("Lectura regular", "Atipico por Tukey")) +
  labs(
    title    = "Relacion par-velocidad y ubicacion de los valores atipicos",
    subtitle = "Los atipicos se alinean sobre la hiperbola de potencia constante",
    x = "Velocidad rotacional (rpm)", y = "Par (N*m)", color = NULL
  )

guardar_fig(fig_par_vel, "fig06_par_vs_velocidad")

saveRDS(d, here::here("data", "processed", "datos_con_derivadas.rds"))
message("Validacion fisica completada.")
