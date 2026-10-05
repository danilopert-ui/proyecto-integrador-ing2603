# =============================================================================
#  PROYECTO INTEGRADOR — AVANCE 2: ANALISIS INFERENCIAL Y PRUEBAS DE HIPOTESIS
#  Estadistica Aplicada al Analisis de Datos de Sistemas Electronicos (ING-2603)
#  Docente: M.C. Jesus Leonel Arce Valdez
#  Equipo XX: ______________________________________________
#
#  Sistema: fresadora industrial instrumentada (AI4I 2020, UCI id 601)
#  Continuacion del Avance 1 (EDA y outliers) en el mismo repositorio.
#
#  Uso: abrir proyecto-integrador.Rproj en RStudio y ejecutar
#       source("R/Proyecto_Avance2_EquipoXX.R")
#  Salidas: output/avance2/tables y output/avance2/figs
# =============================================================================


# -----------------------------------------------------------------------------
# 0. ENTORNO REPRODUCIBLE
# -----------------------------------------------------------------------------

paquetes <- c("ggplot2", "dplyr", "tidyr", "car", "patchwork")
faltantes <- paquetes[!(paquetes %in% rownames(installed.packages()))]
if (length(faltantes) > 0) install.packages(faltantes, repos = "https://cloud.r-project.org")

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(tidyr); library(car); library(patchwork)
})

set.seed(2026)   # SEMILLA FIJA: gobierna los submuestreos de Shapiro-Wilk

ARCHIVO <- file.path("data", "raw", "ai4i2020.csv")
if (!file.exists(ARCHIVO)) {
  stop("No se encuentra ", ARCHIVO, ". Abre proyecto-integrador.Rproj antes de ejecutar.",
       "\nDirectorio actual: ", getwd(), call. = FALSE)
}

DIR_TAB <- file.path("output", "avance2", "tables")
DIR_FIG <- file.path("output", "avance2", "figs")
for (d in c(DIR_TAB, DIR_FIG)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

ALFA <- 0.05
guardar_tabla <- function(df, nombre) write.csv(df, file.path(DIR_TAB, paste0(nombre, ".csv")), row.names = FALSE)
guardar_fig   <- function(p, nombre, w = 8, h = 5)
  ggsave(file.path(DIR_FIG, paste0(nombre, ".png")), p, width = w, height = h, dpi = 300, bg = "white")

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank()))

# Autocorrelacion de orden 1 (verificacion de independencia de una serie)
rho1 <- function(x) acf(x, plot = FALSE, lag.max = 1)$acf[2]

# Shapiro-Wilk admite maximo 5000 datos: submuestra reproducible si hace falta
shapiro_sub <- function(x) {
  x_use <- if (length(x) > 5000) sample(x, 5000) else x
  r <- shapiro.test(x_use); c(n = length(x_use), W = unname(r$statistic), p = r$p.value)
}

# Games-Howell: comparaciones multiples sin suponer varianzas ni tamaños iguales
games_howell <- function(y, g, conf = 0.95) {
  g <- droplevels(as.factor(g)); niv <- levels(g); k <- length(niv)
  m <- tapply(y, g, mean); v <- tapply(y, g, var); n <- tapply(y, g, length)
  pares <- combn(niv, 2)
  do.call(rbind, lapply(seq_len(ncol(pares)), function(j) {
    a <- pares[1, j]; b <- pares[2, j]
    dif <- m[b] - m[a]
    se  <- sqrt(v[a] / n[a] + v[b] / n[b])
    gl  <- (v[a] / n[a] + v[b] / n[b])^2 /
           ((v[a] / n[a])^2 / (n[a] - 1) + (v[b] / n[b])^2 / (n[b] - 1))
    tst <- abs(dif) / se
    qc  <- qtukey(conf, k, gl) / sqrt(2)
    data.frame(comparacion = paste(b, "-", a), diferencia = unname(dif),
               IC95_inf = unname(dif - qc * se), IC95_sup = unname(dif + qc * se),
               gl = unname(gl),
               p_ajustado = unname(ptukey(tst * sqrt(2), k, gl, lower.tail = FALSE)))
  }))
}


# -----------------------------------------------------------------------------
# 1. CARGA, VARIABLES DERIVADAS Y CONTROL DE CALIDAD DE ETIQUETAS
# -----------------------------------------------------------------------------

datos <- read.csv(ARCHIVO, check.names = FALSE, fileEncoding = "UTF-8-BOM")
names(datos) <- c("udi", "producto", "variante", "temp_aire_K", "temp_proc_K",
                  "velocidad_rpm", "par_Nm", "desgaste_min", "falla",
                  "twf", "hdf", "pwf", "osf", "rnf")

datos <- datos |>
  mutate(
    variante     = factor(variante, levels = c("L", "M", "H")),
    delta_T_K    = temp_proc_K - temp_aire_K,                    # gradiente termico
    potencia_W   = par_Nm * velocidad_rpm * 2 * pi / 60,         # potencia mecanica
    n_modos      = twf + hdf + pwf + osf,
    modo = case_when(
      falla == 0 & n_modos == 0 ~ "Sin falla",
      n_modos > 1               ~ "Múltiple",
      n_modos == 0              ~ "No identificado",
      twf == 1 ~ "TWF", hdf == 1 ~ "HDF", pwf == 1 ~ "PWF", osf == 1 ~ "OSF"
    )
  )

# Inconsistencias de etiquetado documentadas en la bitacora
calidad_etiquetas <- tibble::tibble(
  verificacion = c("Registros totales",
                   "Fallas registradas (Machine failure = 1)",
                   "Falla registrada sin ningun modo asignado",
                   "Fallas con mas de un modo simultaneo",
                   "Banderas RNF (falla aleatoria)",
                   "RNF con Machine failure = 0 (inconsistente)"),
  n = c(nrow(datos), sum(datos$falla),
        sum(datos$modo == "No identificado"),
        sum(datos$modo == "Múltiple"),
        sum(datos$rnf),
        sum(datos$rnf == 1 & datos$falla == 0))
)
print(calidad_etiquetas)
guardar_tabla(calidad_etiquetas, "00_calidad_etiquetas")

sanos <- datos |> filter(falla == 0)


# -----------------------------------------------------------------------------
# 2. INTERVALOS DE CONFIANZA (95 %) PARA PARAMETROS OPERACIONALES
# -----------------------------------------------------------------------------

# IC de la media basado en t. Si la serie esta autocorrelacionada (ajustar = TRUE)
# se usa el tamaño de muestra efectivo n_ef = n (1 - rho1) / (1 + rho1).
ic_media <- function(x, parametro, unidad, poblacion, ajustar = FALSE) {
  n_ef <- if (ajustar) length(x) * (1 - rho1(x)) / (1 + rho1(x)) else length(x)
  se   <- sd(x) / sqrt(n_ef)
  tibble::tibble(parametro = parametro, poblacion = poblacion, unidad = unidad,
                 n = length(x), n_efectivo = n_ef, estimacion = mean(x), desv_est = sd(x),
                 IC95_inf = mean(x) - qt(0.975, n_ef - 1) * se,
                 IC95_sup = mean(x) + qt(0.975, n_ef - 1) * se)
}

ic_tasa <- prop.test(sum(datos$falla), nrow(datos), conf.level = 0.95, correct = FALSE)
twf_desgaste <- datos |> filter(modo == "TWF") |> pull(desgaste_min)

ic_tabla <- bind_rows(
  ic_media(sanos$potencia_W,    "Potencia mecánica del husillo", "W",   "Ciclos sin falla"),
  ic_media(sanos$par_Nm,        "Par en el husillo",             "N·m", "Ciclos sin falla"),
  ic_media(sanos$velocidad_rpm, "Velocidad del husillo",         "rpm", "Ciclos sin falla"),
  ic_media(datos$delta_T_K,     "Gradiente térmico proceso-aire","K",   "Todos los ciclos", ajustar = TRUE),
  ic_media(twf_desgaste,        "Desgaste al ocurrir falla de herramienta", "min", "Ciclos con TWF"),
  tibble::tibble(parametro = "Tasa de falla por ciclo", poblacion = "Todos los ciclos",
                 unidad = "%", n = nrow(datos), n_efectivo = nrow(datos), estimacion = 100 * unname(ic_tasa$estimate),
                 desv_est = NA, IC95_inf = 100 * ic_tasa$conf.int[1], IC95_sup = 100 * ic_tasa$conf.int[2])
)
print(ic_tabla, width = Inf)
guardar_tabla(ic_tabla |> mutate(across(where(is.numeric), ~ round(.x, 3))), "01_intervalos_confianza")

# Intervalo de prediccion (95 %) del desgaste al fallar: donde cae UNA falla
# individual, no la media. Es el que sirve para fijar una politica de reemplazo.
n_twf <- length(twf_desgaste)
ip_twf <- mean(twf_desgaste) + c(-1, 1) * qt(0.975, n_twf - 1) * sd(twf_desgaste) * sqrt(1 + 1 / n_twf)
cat(sprintf("TWF: IC95 de la media [%.1f, %.1f] min | IP95 individual [%.1f, %.1f] min | rango [%d, %d]\n",
            ic_tabla$IC95_inf[5], ic_tabla$IC95_sup[5], ip_twf[1], ip_twf[2],
            min(twf_desgaste), max(twf_desgaste)))
guardar_tabla(tibble::tibble(media = mean(twf_desgaste), IP95_inf = ip_twf[1], IP95_sup = ip_twf[2],
                             minimo = min(twf_desgaste), maximo = max(twf_desgaste)) |>
                mutate(across(everything(), ~ round(.x, 2))), "01b_prediccion_desgaste_TWF")


# -----------------------------------------------------------------------------
# 3. VERIFICACION DE INDEPENDENCIA (supuesto previo a toda prueba t o ANOVA)
#    Los registros forman una serie temporal: se mide la autocorrelacion de
#    orden 1 de cada variable analizada.
# -----------------------------------------------------------------------------

autocorr <- tibble::tibble(
  variable = c("Gradiente térmico ΔT", "Par", "Velocidad", "Potencia mecánica",
               "Desgaste (serie completa)", "Desgaste entre fallas consecutivas"),
  rho1 = c(rho1(datos$delta_T_K), rho1(datos$par_Nm), rho1(datos$velocidad_rpm),
           rho1(datos$potencia_W), rho1(datos$desgaste_min),
           rho1(datos$desgaste_min[datos$falla == 1]))
) |> mutate(n_efectivo_por_cada_1000 = round(1000 * (1 - rho1) / (1 + rho1), 1))
print(autocorr)
guardar_tabla(autocorr |> mutate(rho1 = round(rho1, 4)), "01c_autocorrelacion")


# -----------------------------------------------------------------------------
# 4. H1 — PRUEBA t DE UNA MUESTRA Y EQUIVALENCIA (TOST): GRADIENTE TERMICO
#    H0: mu_dT = 10 K     H1: mu_dT != 10 K
#    Margen de equivalencia +-0.1 K = resolucion del sensor de temperatura.
#    La serie esta fuertemente autocorrelacionada: se reporta la prueba
#    ingenua y la corregida por tamaño de muestra efectivo (AR(1)), contrastada
#    con el metodo de medias por lotes.
# -----------------------------------------------------------------------------

MARGEN <- 0.1
x_dT   <- datos$delta_T_K
n_dT   <- length(x_dT); m_dT <- mean(x_dT); s_dT <- sd(x_dT)

prueba_t_una <- function(m, s, n, mu0, margen) {
  se  <- s / sqrt(n); gl <- n - 1; t0 <- (m - mu0) / se
  p   <- 2 * pt(-abs(t0), gl)
  p_tost <- max(pt((m - (mu0 - margen)) / se, gl, lower.tail = FALSE),
                pt((m - (mu0 + margen)) / se, gl))
  c(n = n, t = t0, gl = gl, p_valor = p,
    IC95_inf = m - qt(0.975, gl) * se, IC95_sup = m + qt(0.975, gl) * se,
    IC90_inf = m - qt(0.95, gl) * se,  IC90_sup = m + qt(0.95, gl) * se, p_TOST = p_tost)
}

rho_dT <- rho1(x_dT)
n_ef   <- n_dT * (1 - rho_dT) / (1 + rho_dT)

lotes  <- tapply(x_dT, rep(1:10, each = n_dT / 10), mean)   # 10 lotes de 1000 registros

h1 <- rbind(
  "Ingenua (supone independencia)"  = prueba_t_una(m_dT, s_dT, n_dT, 10, MARGEN),
  "Corregida AR(1), n efectivo"     = prueba_t_una(m_dT, s_dT, n_ef, 10, MARGEN),
  "Medias por lotes (10 x 1000)"    = prueba_t_una(mean(lotes), sd(lotes), 10, 10, MARGEN)
)
h1 <- tibble::as_tibble(h1, rownames = "metodo") |>
  mutate(media = m_dT, d_cohen = (m_dT - 10) / s_dT, .after = metodo)
sw_h1 <- shapiro_sub(x_dT)
cat(sprintf("rho1(dT) = %.4f -> n efectivo = %.1f | Shapiro-Wilk W = %.3f, p = %.2g\n",
            rho_dT, n_ef, sw_h1["W"], sw_h1["p"]))
print(h1, width = Inf)
guardar_tabla(h1 |> mutate(across(where(is.numeric), ~ signif(.x, 5))), "02_H1_t_una_muestra")


# -----------------------------------------------------------------------------
# 5. H2 — PRUEBA t DE DOS MUESTRAS (WELCH): DESGASTE EN CICLOS CON Y SIN FALLA
#    H0: mu_falla = mu_sano     H1: mu_falla != mu_sano
# -----------------------------------------------------------------------------

d_falla <- datos |> filter(falla == 1) |> pull(desgaste_min)
d_sano  <- sanos$desgaste_min

t_h2  <- t.test(d_falla, d_sano, var.equal = FALSE)
lev_h2 <- leveneTest(desgaste_min ~ factor(falla), data = datos, center = median)
mw_h2 <- wilcox.test(d_falla, d_sano, conf.int = FALSE)
s_p   <- sqrt(((length(d_falla) - 1) * var(d_falla) + (length(d_sano) - 1) * var(d_sano)) /
              (length(d_falla) + length(d_sano) - 2))

h2 <- tibble::tibble(
  media_falla = mean(d_falla), media_sano = mean(d_sano),
  n_falla = length(d_falla), n_sano = length(d_sano),
  diferencia = mean(d_falla) - mean(d_sano),
  IC95_inf = t_h2$conf.int[1], IC95_sup = t_h2$conf.int[2],
  t = unname(t_h2$statistic), gl = unname(t_h2$parameter), p_valor = t_h2$p.value,
  d_cohen = (mean(d_falla) - mean(d_sano)) / s_p,
  levene_p = lev_h2$`Pr(>F)`[1],
  shapiro_p_falla = shapiro_sub(d_falla)["p"], shapiro_p_sano = shapiro_sub(d_sano)["p"],
  mann_whitney_p = mw_h2$p.value
)
print(h2, width = Inf)
guardar_tabla(h2 |> mutate(across(where(is.numeric), ~ signif(.x, 5))), "03_H2_t_dos_muestras")


# -----------------------------------------------------------------------------
# 6. H3 — ANOVA DE UN FACTOR: DESGASTE SEGUN EL MODO DE FALLA
#    H0: mu_SinFalla = mu_TWF = mu_HDF = mu_PWF = mu_OSF
#    Se excluyen los registros con modo multiple o no identificado (ver bitacora)
# -----------------------------------------------------------------------------

NIV_MODO <- c("Sin falla", "HDF", "PWF", "TWF", "OSF")
d3 <- datos |> filter(modo %in% NIV_MODO) |> mutate(modo = factor(modo, levels = NIV_MODO))

desc_h3 <- d3 |> group_by(modo) |>
  summarise(n = n(), media = mean(desgaste_min), desv_est = sd(desgaste_min),
            IC95_inf = media - qt(0.975, n - 1) * desv_est / sqrt(n),
            IC95_sup = media + qt(0.975, n - 1) * desv_est / sqrt(n), .groups = "drop")
print(desc_h3)
guardar_tabla(desc_h3 |> mutate(across(where(is.numeric), ~ round(.x, 2))), "04_H3_descriptivos")

mod_h3  <- aov(desgaste_min ~ modo, data = d3)
tab_h3  <- summary(mod_h3)[[1]]
res_h3  <- residuals(mod_h3)
eta2_h3 <- tab_h3$`Sum Sq`[1] / sum(tab_h3$`Sum Sq`)
omega2_h3 <- (tab_h3$`Sum Sq`[1] - tab_h3$Df[1] * tab_h3$`Mean Sq`[2]) /
             (sum(tab_h3$`Sum Sq`) + tab_h3$`Mean Sq`[2])
sw_h3   <- shapiro_sub(res_h3)
lev_h3  <- leveneTest(desgaste_min ~ modo, data = d3, center = median)
welch_h3 <- oneway.test(desgaste_min ~ modo, data = d3, var.equal = FALSE)
kw_h3   <- kruskal.test(desgaste_min ~ modo, data = d3)

anova_h3 <- tibble::tibble(
  prueba = c("ANOVA clásico", "ANOVA de Welch", "Kruskal-Wallis"),
  estadistico = c(tab_h3$`F value`[1], unname(welch_h3$statistic), unname(kw_h3$statistic)),
  gl1 = c(tab_h3$Df[1], unname(welch_h3$parameter[1]), unname(kw_h3$parameter)),
  gl2 = c(tab_h3$Df[2], unname(welch_h3$parameter[2]), NA),
  p_valor = c(tab_h3$`Pr(>F)`[1], welch_h3$p.value, kw_h3$p.value),
  eta2 = c(eta2_h3, NA, NA), omega2 = c(omega2_h3, NA, NA)
)
supuestos_h3 <- tibble::tibble(shapiro_n = sw_h3["n"], shapiro_W = sw_h3["W"], shapiro_p = sw_h3["p"],
                               levene_F = lev_h3$`F value`[1], levene_p = lev_h3$`Pr(>F)`[1],
                               razon_var_max_min = max(desc_h3$desv_est^2) / min(desc_h3$desv_est^2))
print(anova_h3); print(supuestos_h3)
guardar_tabla(anova_h3 |> mutate(across(where(is.numeric), ~ signif(.x, 5))), "05_H3_anova")
guardar_tabla(supuestos_h3 |> mutate(across(where(is.numeric), ~ signif(.x, 5))), "06_H3_supuestos")

gh_h3 <- games_howell(d3$desgaste_min, d3$modo)
print(gh_h3)
guardar_tabla(gh_h3 |> mutate(across(where(is.numeric), ~ signif(.x, 5))), "07_H3_games_howell")


# -----------------------------------------------------------------------------
# 7. H4 — ANOVA DE UN FACTOR: PAR SEGUN LA VARIANTE DE PRODUCTO
#    H0: mu_L = mu_M = mu_H     H1: al menos una media difiere
# -----------------------------------------------------------------------------

desc_h4 <- datos |> group_by(variante) |>
  summarise(n = n(), media = mean(par_Nm), desv_est = sd(par_Nm),
            IC95_inf = media - qt(0.975, n - 1) * desv_est / sqrt(n),
            IC95_sup = media + qt(0.975, n - 1) * desv_est / sqrt(n), .groups = "drop")

mod_h4  <- aov(par_Nm ~ variante, data = datos)
tab_h4  <- summary(mod_h4)[[1]]
res_h4  <- residuals(mod_h4)
eta2_h4 <- tab_h4$`Sum Sq`[1] / sum(tab_h4$`Sum Sq`)
sw_h4   <- shapiro_sub(res_h4)
lev_h4  <- leveneTest(par_Nm ~ variante, data = datos, center = median)
tk_h4   <- TukeyHSD(mod_h4)$variante

# Efecto minimo detectable: con la n del grupo mas pequeño frente al mas grande
n_arm  <- 2 / (1 / min(desc_h4$n) + 1 / max(desc_h4$n))
mde_h4 <- power.t.test(n = n_arm, sd = sqrt(tab_h4$`Mean Sq`[2]), sig.level = ALFA, power = 0.80)$delta

h4 <- tibble::tibble(F = tab_h4$`F value`[1], gl1 = tab_h4$Df[1], gl2 = tab_h4$Df[2],
                     p_valor = tab_h4$`Pr(>F)`[1], eta2 = eta2_h4,
                     shapiro_W = sw_h4["W"], shapiro_p = sw_h4["p"],
                     levene_F = lev_h4$`F value`[1], levene_p = lev_h4$`Pr(>F)`[1],
                     efecto_min_detectable_Nm = mde_h4)
tukey_h4 <- tibble::tibble(comparacion = rownames(tk_h4), diferencia = tk_h4[, "diff"],
                           IC95_inf = tk_h4[, "lwr"], IC95_sup = tk_h4[, "upr"], p_ajustado = tk_h4[, "p adj"])
print(desc_h4); print(h4, width = Inf); print(tukey_h4)
guardar_tabla(desc_h4 |> mutate(across(where(is.numeric), ~ round(.x, 3))), "08_H4_descriptivos")
guardar_tabla(h4 |> mutate(across(where(is.numeric), ~ signif(.x, 5))), "09_H4_anova")
guardar_tabla(tukey_h4 |> mutate(across(where(is.numeric), ~ signif(.x, 4))), "10_H4_tukey")


# -----------------------------------------------------------------------------
# 8. DIAGNOSTICO GRAFICO
# -----------------------------------------------------------------------------

COL_MODO <- c("Sin falla" = "#9DB4C0", HDF = "#E1A100", PWF = "#A23B72", TWF = "#D1495B", OSF = "#2E86AB")

# --- Figura 1: H1, distribucion del gradiente termico y banda de equivalencia
ic_bandas <- tibble::tibble(metodo = c("IC 95 % ingenuo", "IC 95 % corregido"),
                            inf = c(h1$IC95_inf[1], h1$IC95_inf[2]), sup = c(h1$IC95_sup[1], h1$IC95_sup[2]),
                            y = c(0.47, 0.44))
fig_h1 <- ggplot(datos, aes(delta_T_K)) +
  annotate("rect", xmin = 10 - MARGEN, xmax = 10 + MARGEN, ymin = -Inf, ymax = Inf,
           fill = "#3CAE6A", alpha = 0.25) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 0.1, fill = "#2E86AB",
                 color = "white", alpha = 0.8) +
  geom_vline(xintercept = 10, color = "#D1495B", linewidth = 0.9) +
  geom_errorbarh(data = ic_bandas, aes(xmin = inf, xmax = sup, y = y, color = metodo),
                 inherit.aes = FALSE, height = 0.015, linewidth = 1.1) +
  scale_color_manual(values = c("IC 95 % ingenuo" = "#A23B72", "IC 95 % corregido" = "#E1A100"), name = NULL) +
  theme(legend.position = "bottom") +
  labs(title = "H1: gradiente térmico proceso-aire",
       subtitle = "Línea roja: diseño 10 K; banda verde: equivalencia ±0.1 K; barras: IC 95 % ingenuo y corregido",
       x = "ΔT (K)", y = "Densidad")

# --- Figura 2: H2 y H3, desgaste por modo de falla con media e IC95
fig_h3 <- ggplot(d3, aes(modo, desgaste_min, fill = modo)) +
  geom_violin(alpha = 0.55, color = NA, scale = "width") +
  geom_boxplot(width = 0.14, outlier.shape = NA, alpha = 0.9) +
  geom_pointrange(data = desc_h3, aes(y = media, ymin = IC95_inf, ymax = IC95_sup),
                  color = "black", size = 0.35, position = position_nudge(x = 0.28)) +
  scale_fill_manual(values = COL_MODO) +
  labs(title = "H3: desgaste de herramienta según el modo de falla",
       subtitle = "Violín: distribución; caja: cuartiles; punto y barra: media e IC 95 %",
       x = NULL, y = "Desgaste de herramienta (min)") +
  theme(legend.position = "none")

# --- Figura 3: H4, par por variante con media e IC95
fig_h4 <- ggplot(desc_h4, aes(variante, media, color = variante)) +
  geom_pointrange(aes(ymin = IC95_inf, ymax = IC95_sup), size = 0.6, linewidth = 1) +
  scale_color_manual(values = c(L = "#2E86AB", M = "#E1A100", H = "#A23B72")) +
  coord_cartesian(ylim = c(39, 41)) +
  labs(title = "H4: par medio por variante de producto",
       subtitle = "Media e IC 95 %; escala ampliada a ±1 N·m alrededor de 40",
       x = "Variante", y = "Par medio (N·m)") +
  theme(legend.position = "none")

# --- Figura 4: panel de diagnostico de residuos (H3 y H4)
diag_df <- bind_rows(
  tibble::tibble(modelo = "H3: desgaste ~ modo de falla", ajustado = fitted(mod_h3), residuo = res_h3),
  tibble::tibble(modelo = "H4: par ~ variante",           ajustado = fitted(mod_h4), residuo = res_h4)
) |> group_by(modelo) |>
  mutate(res_std = residuo / sd(residuo),
         # desplazamiento horizontal de 1 % del rango, solo para separar puntos
         ajustado_j = ajustado + runif(n(), -1, 1) * 0.01 * diff(range(ajustado))) |>
  ungroup()

fig_qq <- ggplot(diag_df, aes(sample = res_std)) +
  stat_qq(color = "#2E86AB", alpha = 0.3, size = 0.6) +
  stat_qq_line(color = "#D1495B", linewidth = 0.9) +
  facet_wrap(~modelo) +
  labs(title = "QQ-plot de residuos", x = "Cuantiles teóricos", y = "Residuos estandarizados")

fig_rf <- ggplot(diag_df, aes(ajustado_j, residuo)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_point(color = "#A23B72", alpha = 0.15, size = 0.6) +
  facet_wrap(~modelo, scales = "free") +
  labs(title = "Residuos contra valores ajustados", x = "Valor ajustado (media del grupo)", y = "Residuo")

guardar_fig(fig_h1, "fig01_H1_gradiente_termico", 8, 4.5)
guardar_fig(fig_h3, "fig02_H3_desgaste_modo", 8, 5)
guardar_fig(fig_h4, "fig03_H4_par_variante", 6, 4)
guardar_fig(fig_qq / fig_rf + plot_annotation(tag_levels = "a"), "fig04_diagnostico_residuos", 10, 8)


# -----------------------------------------------------------------------------
# 9. REGISTRO DE SESION (trazabilidad)
# -----------------------------------------------------------------------------

sink(file.path(DIR_TAB, "99_sessionInfo.txt"))
cat("Ejecucion:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\nSemilla: 2026\n\n")
print(sessionInfo())
sink()

cat("\nAvance 2 completado. Resultados en output/avance2/\n")
