# =============================================================================
#  PROYECTO INTEGRADOR — ENTREGA FINAL
#  Estadistica Aplicada al Analisis de Datos de Sistemas Electronicos (ING-2603)
#  Docente: M.C. Jesus Leonel Arce Valdez
#  Equipo XX: ______________________________________________
#
#  Sistema: fresadora industrial instrumentada (AI4I 2020, UCI id 601).
#  Ciclo completo de vida de los datos en un solo script:
#    Bloque 1 (U1)  Caracterizacion, limpieza, outliers y QQ-plots
#    Bloque 2 (U2)  Intervalos de confianza, pruebas t, ANOVA, supuestos, eta^2
#    Bloque 3 (U3)  Particion 80/20, regresion multiple, Random Forest, Gradient
#                   Boosting, metricas (RMSE, MAE, R2, AUC, F1) e importancia
#    Bloque 4       Propuesta de optimizacion: sensores y umbrales de alerta
#
#  Uso: abrir proyecto-integrador.Rproj en RStudio y ejecutar
#       source("R/Proyecto_Final_EquipoXX.R")
#  Tiempo aproximado: 2 a 3 minutos. Salidas en output/final/ y data/processed/.
# =============================================================================


# -----------------------------------------------------------------------------
# 0. ENTORNO REPRODUCIBLE
# -----------------------------------------------------------------------------

paquetes <- c("tidyverse", "car", "caret", "randomForest", "gbm", "pROC", "patchwork")
faltan <- paquetes[!(paquetes %in% rownames(installed.packages()))]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages({
  library(tidyverse); library(car); library(caret); library(randomForest)
  library(gbm); library(pROC); library(patchwork)
})

SEMILLA <- 2026
set.seed(SEMILLA)                       # SEMILLA FIJA: no modificar

ARCHIVO <- file.path("data", "raw", "ai4i2020.csv")
if (!file.exists(ARCHIVO)) stop("No se encuentra ", ARCHIVO,
  ". Abre proyecto-integrador.Rproj antes de ejecutar. Directorio actual: ", getwd(), call. = FALSE)

DIR_TAB <- file.path("output", "final", "tables")
DIR_FIG <- file.path("output", "final", "figs")
DIR_PRO <- file.path("data", "processed")
for (d in c(DIR_TAB, DIR_FIG, DIR_PRO)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

tab <- function(df, n, dig = 4) {
  df <- df |> mutate(across(where(is.double), ~ signif(.x, dig)))
  write.csv(df, file.path(DIR_TAB, paste0(n, ".csv")), row.names = FALSE); invisible(df)
}
fig <- function(p, n, w = 8, h = 5)
  ggsave(file.path(DIR_FIG, paste0(n, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank()))
COL <- c(azul = "#2E86AB", ambar = "#E1A100", rojo = "#D1495B", verde = "#3CAE6A", morado = "#A23B72")

shapiro_sub <- function(x) { set.seed(SEMILLA); shapiro.test(if (length(x) > 5000) sample(x, 5000) else x) }
rho1 <- function(x) acf(x, plot = FALSE, lag.max = 1)$acf[2]
cv_pct <- function(x) 100 * sd(x) / abs(mean(x))


# =============================================================================
# BLOQUE 1 — CARACTERIZACION Y LIMPIEZA (UNIDAD 1)
# =============================================================================

crudos <- read_csv(ARCHIVO, show_col_types = FALSE)

datos <- crudos |>
  transmute(
    temp_aire_K   = `Air temperature [K]`,
    temp_proc_K   = `Process temperature [K]`,
    velocidad_rpm = `Rotational speed [rpm]`,
    par_Nm        = `Torque [Nm]`,
    desgaste_min  = `Tool wear [min]`,
    variante      = factor(Type, levels = c("L", "M", "H")),
    falla         = `Machine failure`,
    twf = TWF, hdf = HDF, pwf = PWF, osf = OSF, rnf = RNF
  )

# --- Calidad de datos ---------------------------------------------------------
calidad <- tibble(
  verificacion = c("Registros", "Columnas analizadas", "Valores faltantes", "Registros duplicados",
                   "Fallas registradas", "Fallas sin modo asignado", "Fallas con más de un modo"),
  valor = c(nrow(datos), ncol(datos), sum(is.na(datos)), sum(duplicated(datos)), sum(datos$falla),
            sum(datos$falla == 1 & (datos$twf + datos$hdf + datos$pwf + datos$osf) == 0),
            sum((datos$twf + datos$hdf + datos$pwf + datos$osf) > 1)))
tab(calidad, "b1_01_calidad")

# --- Variables derivadas con significado fisico ------------------------------
datos <- datos |>
  mutate(
    delta_T_K    = temp_proc_K - temp_aire_K,                    # gradiente termico
    potencia_W   = par_Nm * velocidad_rpm * 2 * pi / 60,         # P = T * omega
    carga_desg   = desgaste_min * par_Nm,                        # esfuerzo acumulado (min*N*m)
    n_modos      = twf + hdf + pwf + osf,
    modo = case_when(falla == 0 & n_modos == 0 ~ "Sin falla", n_modos > 1 ~ "Múltiple",
                     n_modos == 0 ~ "No identificado",
                     twf == 1 ~ "TWF", hdf == 1 ~ "HDF", pwf == 1 ~ "PWF", osf == 1 ~ "OSF")
  )

VARS <- c("temp_aire_K", "temp_proc_K", "velocidad_rpm", "par_Nm", "desgaste_min")

# --- Resumen estadistico ------------------------------------------------------
resumen <- datos |> select(all_of(VARS)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "x") |>
  group_by(variable) |>
  summarise(n = n(), media = mean(x), mediana = median(x), desv_est = sd(x),
            RIC = IQR(x), CV_pct = cv_pct(x), minimo = min(x), maximo = max(x), .groups = "drop") |>
  arrange(match(variable, VARS))
print(tab(resumen, "b1_02_resumen_estadistico"))

# --- Outliers: regla 1.5 x RIC y puntaje z ------------------------------------
largo <- datos |> select(all_of(VARS), falla) |>
  pivot_longer(all_of(VARS), names_to = "variable", values_to = "x") |>
  group_by(variable) |>
  mutate(q1 = quantile(x, .25), q3 = quantile(x, .75), ric = q3 - q1,
         atipico = x < q1 - 1.5 * ric | x > q3 + 1.5 * ric,
         atipico_z = abs((x - mean(x)) / sd(x)) > 3) |> ungroup()
outliers <- largo |> group_by(variable) |>
  summarise(valla_inf = first(q1 - 1.5 * ric), valla_sup = first(q3 + 1.5 * ric),
            atipicos_RIC = sum(atipico), atipicos_z = sum(atipico_z),
            fallas_en_atipicos = sum(falla[atipico]),
            tasa_falla_atipicos_pct = ifelse(sum(atipico) > 0, 100 * mean(falla[atipico]), NA),
            .groups = "drop") |> arrange(match(variable, VARS))
print(tab(outliers, "b1_03_outliers"))

# Decision: se CONSERVAN. Los atipicos de par y velocidad son estados reales de
# operacion (siguen la curva P = T*omega) y concentran fallas del sistema.
datos <- datos |>
  mutate(atipico_alguno = (par_Nm < quantile(par_Nm, .25) - 1.5 * IQR(par_Nm) |
                                       par_Nm > quantile(par_Nm, .75) + 1.5 * IQR(par_Nm) |
                                       velocidad_rpm > quantile(velocidad_rpm, .75) + 1.5 * IQR(velocidad_rpm)))
falla_atip <- datos |> group_by(atipico_alguno) |>
  summarise(n = n(), fallas = sum(falla), tasa_falla_pct = 100 * mean(falla), .groups = "drop")
print(tab(falla_atip, "b1_04_fallas_en_atipicos"))

# --- Normalidad (QQ-plots y Shapiro-Wilk) -------------------------------------
normalidad <- map_dfr(VARS, function(v) {
  x <- datos[[v]]; s <- shapiro_sub(x); m <- mean(x); s2 <- mean((x - m)^2)
  tibble(variable = v, W = unname(s$statistic), p_valor = s$p.value,
         asimetria = mean((x - m)^3) / s2^1.5, curtosis = mean((x - m)^4) / s2^2)
})
print(tab(normalidad, "b1_05_normalidad"))

# Datos procesados para la carpeta data/
write_csv(datos |> select(-n_modos, -atipico_alguno), file.path(DIR_PRO, "datos_procesados.csv"))

# --- Figuras del bloque 1 -----------------------------------------------------
etq <- c(temp_aire_K = "Temp. aire (K)", temp_proc_K = "Temp. proceso (K)",
         velocidad_rpm = "Velocidad (rpm)", par_Nm = "Par (N·m)", desgaste_min = "Desgaste (min)")
largo_f <- largo |> mutate(variable = factor(etq[variable], levels = etq))

g_box <- ggplot(largo_f, aes(x = "", y = x)) +
  geom_boxplot(fill = COL["azul"], alpha = .3, outlier.colour = COL["rojo"], outlier.alpha = .5, outlier.size = 1) +
  facet_wrap(~variable, scales = "free", nrow = 1) +
  labs(title = "Distribución y atípicos (regla 1.5 × RIC)", x = NULL, y = NULL)
g_qq <- ggplot(largo_f, aes(sample = x)) +
  stat_qq(alpha = .25, size = .5, colour = COL["azul"]) +
  stat_qq_line(colour = COL["rojo"], linewidth = .8) +
  facet_wrap(~variable, scales = "free", nrow = 1) +
  labs(title = "QQ-plots contra la distribución Normal", x = "Cuantiles teóricos", y = "Cuantiles muestrales")
fig(g_box / g_qq, "f1_boxplots_qqplots", 12, 6.5)


# =============================================================================
# BLOQUE 2 — INFERENCIA Y PRUEBAS DE HIPOTESIS (UNIDAD 2)
# =============================================================================

sanos <- datos |> filter(falla == 0)

# --- Independencia (supuesto previo) ------------------------------------------
autocorr <- tibble(variable = c("delta_T_K", VARS[3:4], "potencia_W"),
                   rho1 = c(rho1(datos$delta_T_K), rho1(datos$velocidad_rpm),
                            rho1(datos$par_Nm), rho1(datos$potencia_W))) |>
  mutate(n_efectivo = nrow(datos) * (1 - rho1) / (1 + rho1))
print(tab(autocorr, "b2_01_autocorrelacion"))

# --- Intervalos de confianza 95 % ---------------------------------------------
ic_t <- function(x, par, uni, n_ef = length(x)) {
  se <- sd(x) / sqrt(n_ef)
  tibble(parametro = par, unidad = uni, n = length(x), n_efectivo = n_ef, media = mean(x),
         IC95_inf = mean(x) - qt(.975, n_ef - 1) * se, IC95_sup = mean(x) + qt(.975, n_ef - 1) * se)
}
twf_des <- datos |> filter(modo == "TWF") |> pull(desgaste_min)
pt_tasa <- prop.test(sum(datos$falla), nrow(datos), correct = FALSE)
ic <- bind_rows(
  ic_t(sanos$potencia_W, "Potencia en ciclos sanos", "W"),
  ic_t(sanos$par_Nm, "Par en ciclos sanos", "N·m"),
  ic_t(datos$delta_T_K, "Gradiente térmico (corregido por autocorrelación)", "K",
       n_ef = autocorr$n_efectivo[1]),
  ic_t(twf_des, "Desgaste al ocurrir TWF", "min"),
  tibble(parametro = "Tasa de falla por ciclo", unidad = "%", n = nrow(datos), n_efectivo = nrow(datos),
         media = 100 * unname(pt_tasa$estimate), IC95_inf = 100 * pt_tasa$conf.int[1],
         IC95_sup = 100 * pt_tasa$conf.int[2]))
ip_twf <- mean(twf_des) + c(-1, 1) * qt(.975, length(twf_des) - 1) * sd(twf_des) * sqrt(1 + 1 / length(twf_des))
ic <- bind_rows(ic, tibble(parametro = "Desgaste al ocurrir TWF (intervalo de PREDICCIÓN)", unidad = "min",
                           n = length(twf_des), n_efectivo = length(twf_des), media = mean(twf_des),
                           IC95_inf = ip_twf[1], IC95_sup = ip_twf[2]))
print(tab(ic, "b2_02_intervalos_confianza"))

# --- H1: t de una muestra, gradiente termico (H0: mu = 10 K) ------------------
n_ef <- autocorr$n_efectivo[1]
se_c <- sd(datos$delta_T_K) / sqrt(n_ef); t_c <- (mean(datos$delta_T_K) - 10) / se_c
t_ing <- t.test(datos$delta_T_K, mu = 10)
h1 <- tibble(metodo = c("Ingenuo (supone independencia)", "Corregido por autocorrelación"),
             n = c(nrow(datos), n_ef), t = c(unname(t_ing$statistic), t_c),
             p_valor = c(t_ing$p.value, 2 * pt(-abs(t_c), n_ef - 1)),
             IC95_inf = c(t_ing$conf.int[1], mean(datos$delta_T_K) - qt(.975, n_ef - 1) * se_c),
             IC95_sup = c(t_ing$conf.int[2], mean(datos$delta_T_K) + qt(.975, n_ef - 1) * se_c))
print(tab(h1, "b2_03_H1_gradiente"))

# --- H2: t de Welch, desgaste en ciclos con y sin falla -----------------------
d_f <- datos$desgaste_min[datos$falla == 1]; d_s <- sanos$desgaste_min
t_h2 <- t.test(d_f, d_s, var.equal = FALSE)
lev_h2 <- leveneTest(desgaste_min ~ factor(falla), data = datos, center = median)
sp <- sqrt(((length(d_f) - 1) * var(d_f) + (length(d_s) - 1) * var(d_s)) / (length(d_f) + length(d_s) - 2))
h2 <- tibble(media_falla = mean(d_f), media_sano = mean(d_s), diferencia = mean(d_f) - mean(d_s),
             IC95_inf = t_h2$conf.int[1], IC95_sup = t_h2$conf.int[2], t = unname(t_h2$statistic),
             gl = unname(t_h2$parameter), p_valor = t_h2$p.value, d_cohen = (mean(d_f) - mean(d_s)) / sp,
             levene_p = lev_h2$`Pr(>F)`[1], mann_whitney_p = wilcox.test(d_f, d_s)$p.value)
print(tab(h2, "b2_04_H2_desgaste_falla"))

# --- H3: ANOVA, desgaste por modo de falla ------------------------------------
NIV <- c("Sin falla", "HDF", "PWF", "TWF", "OSF")
d3 <- datos |> filter(modo %in% NIV) |> mutate(modo = factor(modo, levels = NIV))
m3 <- aov(desgaste_min ~ modo, data = d3); a3 <- summary(m3)[[1]]
desc3 <- d3 |> group_by(modo) |>
  summarise(n = n(), media = mean(desgaste_min), desv_est = sd(desgaste_min),
            IC95_inf = media - qt(.975, n - 1) * desv_est / sqrt(n),
            IC95_sup = media + qt(.975, n - 1) * desv_est / sqrt(n), .groups = "drop")
w3 <- oneway.test(desgaste_min ~ modo, data = d3); kw3 <- kruskal.test(desgaste_min ~ modo, data = d3)
h3 <- tibble(F_clasico = a3$`F value`[1], p_clasico = a3$`Pr(>F)`[1],
             eta2 = a3$`Sum Sq`[1] / sum(a3$`Sum Sq`),
             F_welch = unname(w3$statistic), gl_den_welch = unname(w3$parameter[2]), p_welch = w3$p.value,
             p_kruskal = kw3$p.value,
             shapiro_p_residuos = shapiro_sub(residuals(m3))$p.value,
             levene_p = leveneTest(desgaste_min ~ modo, data = d3, center = median)$`Pr(>F)`[1])
print(desc3); print(tab(h3, "b2_05_H3_anova_modo")); tab(desc3, "b2_05b_H3_descriptivos")

# --- H4: ANOVA, par por variante de producto ----------------------------------
m4 <- aov(par_Nm ~ variante, data = datos); a4 <- summary(m4)[[1]]
h4 <- tibble(F = a4$`F value`[1], gl1 = a4$Df[1], gl2 = a4$Df[2], p_valor = a4$`Pr(>F)`[1],
             eta2 = a4$`Sum Sq`[1] / sum(a4$`Sum Sq`),
             shapiro_p_residuos = shapiro_sub(residuals(m4))$p.value,
             levene_p = leveneTest(par_Nm ~ variante, data = datos, center = median)$`Pr(>F)`[1])
print(tab(h4, "b2_06_H4_anova_variante"))

# --- Figura del bloque 2 ------------------------------------------------------
g_h3 <- ggplot(d3, aes(modo, desgaste_min, fill = modo)) +
  geom_violin(alpha = .5, colour = NA, scale = "width") +
  geom_boxplot(width = .13, outlier.shape = NA) +
  geom_pointrange(data = desc3, aes(y = media, ymin = IC95_inf, ymax = IC95_sup),
                  position = position_nudge(x = .27), size = .3) +
  scale_fill_manual(values = c("Sin falla" = "#9DB4C0", HDF = COL[["ambar"]], PWF = COL[["morado"]],
                               TWF = COL[["rojo"]], OSF = COL[["azul"]])) +
  labs(title = "H3: desgaste de herramienta por modo de falla", x = NULL, y = "Desgaste (min)") +
  theme(legend.position = "none")
g_dT <- ggplot(datos, aes(delta_T_K)) +
  geom_histogram(binwidth = .1, fill = COL["azul"], colour = "white", alpha = .8) +
  geom_vline(xintercept = 10, colour = COL["rojo"], linewidth = .9) +
  geom_vline(xintercept = 8.6, colour = COL["ambar"], linewidth = .9, linetype = "dashed") +
  annotate("text", x = 8.62, y = Inf, vjust = 1.5, hjust = 0, label = "Umbral HDF 8.6 K", colour = "#9A6F00", size = 3.4) +
  annotate("text", x = 10.03, y = Inf, vjust = 3, hjust = 0, label = "Diseño 10 K", colour = COL["rojo"], size = 3.4) +
  labs(title = "H1: gradiente térmico ΔT (bimodal)", x = "ΔT (K)", y = "Frecuencia")
fig(g_h3 | g_dT, "f2_inferencia", 12, 4.6)


# =============================================================================
# BLOQUE 3 — MODELADO PREDICTIVO Y EVALUACION (UNIDAD 3)
# =============================================================================

# ---------------- 3A. Regresion: par del husillo (sensor virtual) -------------
d_reg <- datos |> select(par_Nm, velocidad_rpm, temp_aire_K, temp_proc_K, desgaste_min, variante)
set.seed(SEMILLA)
idx_r <- createDataPartition(d_reg$par_Nm, p = .80, list = FALSE)
tr_r <- d_reg[idx_r, ]; te_r <- d_reg[-idx_r, ]

m_lm  <- lm(par_Nm ~ ., data = tr_r)
m_lmf <- lm(par_Nm ~ I(1 / velocidad_rpm) + temp_aire_K + temp_proc_K + desgaste_min + variante, data = tr_r)
vif_lm <- vif(m_lm)
diag_lm <- tibble(shapiro_p = shapiro_sub(residuals(m_lm))$p.value, breusch_pagan_p = ncvTest(m_lm)$p,
                  VIF_temp_aire = vif_lm["temp_aire_K", 1], VIF_temp_proc = vif_lm["temp_proc_K", 1])
print(tab(diag_lm, "b3_01_diagnostico_lm"))

set.seed(SEMILLA); m_rf <- randomForest(par_Nm ~ ., data = tr_r, ntree = 500, importance = TRUE)
set.seed(SEMILLA)
m_gb <- gbm(par_Nm ~ ., data = as.data.frame(tr_r), distribution = "gaussian", n.trees = 1500,
            interaction.depth = 3, shrinkage = .02, n.minobsinnode = 20, bag.fraction = .8,
            cv.folds = 5, n.cores = 1, verbose = FALSE)
nt_r <- gbm.perf(m_gb, method = "cv", plot.it = FALSE)

met_r <- function(nombre, ptr, pte) bind_rows(
  tibble(modelo = nombre, conjunto = "Entrenamiento", RMSE = RMSE(ptr, tr_r$par_Nm), MAE = MAE(ptr, tr_r$par_Nm), R2 = R2(ptr, tr_r$par_Nm)),
  tibble(modelo = nombre, conjunto = "Prueba",        RMSE = RMSE(pte, te_r$par_Nm), MAE = MAE(pte, te_r$par_Nm), R2 = R2(pte, te_r$par_Nm)))
metricas_reg <- bind_rows(
  met_r("Regresión lineal múltiple", predict(m_lm, tr_r), predict(m_lm, te_r)),
  met_r("Regresión lineal con 1/ω", predict(m_lmf, tr_r), predict(m_lmf, te_r)),
  met_r("Random Forest", predict(m_rf, tr_r), predict(m_rf, te_r)),
  met_r("Gradient Boosting", predict(m_gb, as.data.frame(tr_r), n.trees = nt_r),
        predict(m_gb, as.data.frame(te_r), n.trees = nt_r)))
print(tab(metricas_reg, "b3_02_metricas_regresion"))

# ---------------- 3B. Clasificacion: deteccion de fallas ----------------------
d_cl <- datos |> transmute(falla = factor(ifelse(falla == 1, "Si", "No"), levels = c("No", "Si")),
                           velocidad_rpm, par_Nm, temp_aire_K, temp_proc_K, desgaste_min, variante,
                           potencia_W, delta_T_K, carga_desg)
set.seed(SEMILLA)
idx_c <- createDataPartition(d_cl$falla, p = .80, list = FALSE)
tr_c <- d_cl[idx_c, ]; te_c <- d_cl[-idx_c, ]

SENSORES  <- c("velocidad_rpm", "par_Nm", "temp_aire_K", "temp_proc_K", "desgaste_min", "variante")
FISICAS   <- c("potencia_W", "delta_T_K", "carga_desg", "velocidad_rpm", "par_Nm", "desgaste_min")

f1 <- function(p, o, u) { pr <- p >= u; vp <- sum(pr & o == "Si")
  pc <- vp / max(sum(pr), 1); rc <- vp / sum(o == "Si"); if (pc + rc == 0) 0 else 2 * pc * rc / (pc + rc) }
umbral_f1 <- function(p, o) { us <- seq(.05, .9, .01); us[which.max(sapply(us, \(u) f1(p, o, u)))] }
eval_c <- function(nombre, p_te, u) {
  pr <- factor(ifelse(p_te >= u, "Si", "No"), levels = c("No", "Si"))
  cm <- confusionMatrix(pr, te_c$falla, positive = "Si")
  tibble(modelo = nombre, umbral = u, exactitud = unname(cm$overall["Accuracy"]),
         precision = unname(cm$byClass["Precision"]), sensibilidad = unname(cm$byClass["Sensitivity"]),
         F1 = f1(p_te, te_c$falla, u),
         AUC = as.numeric(auc(roc(te_c$falla, p_te, levels = c("No", "Si"), direction = "<", quiet = TRUE))),
         fallas_detectadas = cm$table["Si", "Si"], falsas_alarmas = cm$table["Si", "No"])
}
rf_clas <- function(vars) {
  set.seed(SEMILLA)
  m <- randomForest(reformulate(vars, "falla"), data = tr_c, ntree = 500, importance = TRUE)
  list(m = m, u = umbral_f1(predict(m, type = "prob")[, "Si"], tr_c$falla),   # umbral con OOB, no con prueba
       p = predict(m, te_c, type = "prob")[, "Si"])
}

m_log <- glm(reformulate(SENSORES, "falla"), data = tr_c, family = binomial)
p_log <- predict(m_log, te_c, type = "response")
u_log <- umbral_f1(predict(m_log, type = "response"), tr_c$falla)

rf_s <- rf_clas(SENSORES)
rf_f <- rf_clas(FISICAS)

tr_g <- tr_c |> mutate(y = as.integer(falla == "Si")) |> select(y, all_of(SENSORES))
set.seed(SEMILLA)
m_gbc <- gbm(y ~ ., data = as.data.frame(tr_g), distribution = "bernoulli", n.trees = 3000,
             interaction.depth = 4, shrinkage = .02, n.minobsinnode = 10, cv.folds = 5,
             n.cores = 1, verbose = FALSE)
nt_c <- gbm.perf(m_gbc, method = "cv", plot.it = FALSE)
p_gbc <- predict(m_gbc, as.data.frame(te_c), n.trees = nt_c, type = "response")
u_gbc <- umbral_f1(predict(m_gbc, as.data.frame(tr_g), n.trees = nt_c, type = "response"), tr_c$falla)

metricas_cl <- bind_rows(
  eval_c("Referencia: nunca predecir falla", rep(0, nrow(te_c)), .5),
  eval_c("Regresión logística (sensores)", p_log, u_log),
  eval_c("Random Forest (sensores)", rf_s$p, rf_s$u),
  eval_c("Gradient Boosting (sensores)", p_gbc, u_gbc),
  eval_c("Random Forest (variables físicas)", rf_f$p, rf_f$u))
print(tab(metricas_cl, "b3_03_metricas_clasificacion"), width = Inf)

# ---------------- 3C. Importancia de variables --------------------------------
imp <- bind_rows(
  tibble(tarea = "Regresión del par (RF, %IncMSE)", variable = rownames(importance(m_rf)),
         imp = importance(m_rf, type = 1)[, 1]),
  tibble(tarea = "Detección de fallas (RF, MeanDecreaseAccuracy)", variable = rownames(importance(rf_s$m)),
         imp = importance(rf_s$m, type = 1)[, 1]),
  tibble(tarea = "Detección de fallas, variables físicas (RF)", variable = rownames(importance(rf_f$m)),
         imp = importance(rf_f$m, type = 1)[, 1])) |>
  group_by(tarea) |> mutate(imp_rel = 100 * pmax(imp, 0) / max(imp)) |> ungroup()
tab(imp, "b3_04_importancia")


# =============================================================================
# BLOQUE 4 — PROPUESTA DE OPTIMIZACION
# =============================================================================

# --- 4A. Prueba de eliminacion de sensores en la deteccion de fallas ----------
ablacion <- map_dfr(list(
  "Ninguno (modelo completo)" = SENSORES,
  "Sensor de par"             = setdiff(SENSORES, "par_Nm"),
  "Encoder de velocidad"      = setdiff(SENSORES, "velocidad_rpm"),
  "Ambos sensores de temperatura" = setdiff(SENSORES, c("temp_aire_K", "temp_proc_K")),
  "Contador de desgaste"      = setdiff(SENSORES, "desgaste_min"),
  "Variante de producto"      = setdiff(SENSORES, "variante")), function(v) {
    r <- rf_clas(v); e <- eval_c("", r$p, r$u)
    tibble(F1 = e$F1, AUC = e$AUC, fallas_detectadas = e$fallas_detectadas, falsas_alarmas = e$falsas_alarmas)
  }, .id = "entrada_eliminada") |>
  mutate(cambio_F1 = F1 - first(F1))
print(tab(ablacion, "b4_01_eliminacion_sensores"))

# --- 4B. Umbrales de alerta deducidos de los datos ----------------------------
pot_falla_pwf <- datos |> filter(pwf == 1) |> pull(potencia_W)
pot_sana <- sanos$potencia_W
osf_carga <- datos |> filter(osf == 1) |> pull(carga_desg)
hdf <- datos |> filter(hdf == 1)
umbrales <- tibble(
  magnitud = c("Potencia mecánica (mínimo)", "Potencia mecánica (máximo)",
               "Desgaste de herramienta", "Desgaste × par", "Gradiente térmico ΔT",
               "Velocidad (para falla térmica)"),
  falla_asociada = c("PWF", "PWF", "TWF", "OSF", "HDF", "HDF"),
  valor_limite = c(max(pot_falla_pwf[pot_falla_pwf < 6000]), min(pot_falla_pwf[pot_falla_pwf > 6000]),
                   min(twf_des), min(osf_carga), max(hdf$delta_T_K), max(hdf$velocidad_rpm)),
  observado_en_ciclos_sanos = c(min(pot_sana), max(pot_sana), max(sanos$desgaste_min),
                                max(sanos$carga_desg), min(sanos$delta_T_K), NA))
print(tab(umbrales, "b4_02_umbrales_observados"))

# Evaluacion de la regla de alerta propuesta. Los umbrales llevan un margen de
# anticipacion respecto a los limites de falla observados (tabla b4_02).
# NOTA: se dedujeron con todos los datos; en el AI4I las etiquetas se generaron
# con reglas de este tipo, asi que la cobertura es optimista y debe validarse.
regla <- datos |>
  mutate(a_potencia = potencia_W < 3700 | potencia_W > 8600,
         a_termica  = delta_T_K < 9.0 & velocidad_rpm < 1400,
         a_herramienta = desgaste_min >= 190 | carga_desg >= 10000,
         alerta = a_potencia | a_termica | a_herramienta)
resumen_regla <- function(nombre, a) tibble(
  componente = nombre, ciclos_con_alerta = sum(a), pct_ciclos = 100 * mean(a),
  fallas_anticipadas = sum(a & regla$falla == 1), pct_de_fallas = 100 * sum(a & regla$falla == 1) / sum(regla$falla),
  fallas_PWF = sum(a & regla$pwf == 1), fallas_HDF = sum(a & regla$hdf == 1),
  fallas_TWF = sum(a & regla$twf == 1), fallas_OSF = sum(a & regla$osf == 1))
eval_regla <- bind_rows(
  resumen_regla("Alarma de potencia (P < 3700 W o P > 8600 W)", regla$a_potencia),
  resumen_regla("Alarma térmica (ΔT < 9.0 K y ω < 1400 rpm)", regla$a_termica),
  resumen_regla("Aviso de cambio de herramienta (desgaste ≥ 190 min o desgaste×par ≥ 10 000)", regla$a_herramienta),
  resumen_regla("Regla completa", regla$alerta))
fallas_no_cubiertas <- regla |> filter(falla == 1, !alerta) |> count(modo)
print(tab(eval_regla, "b4_03_regla_alerta"), width = Inf); print(fallas_no_cubiertas)
tab(fallas_no_cubiertas, "b4_04_fallas_no_cubiertas")


# =============================================================================
# FIGURAS DEL BLOQUE 3
# =============================================================================

g_res <- ggplot(tibble(aj = fitted(m_lm), r = residuals(m_lm)), aes(aj, r)) +
  geom_point(alpha = .15, size = .6, colour = COL["azul"]) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = COL["rojo"]) +
  labs(title = "Residuos de la regresión lineal", subtitle = "Curva en U: relación hiperbólica P = T·ω",
       x = "Par ajustado (N·m)", y = "Residuo (N·m)")

roc_d <- map2_dfr(list(p_log, rf_s$p, p_gbc, rf_f$p),
                  c("Logística", "Random Forest", "Gradient Boosting", "RF variables físicas"), function(p, n) {
  r <- roc(te_c$falla, p, quiet = TRUE)
  tibble(modelo = sprintf("%s (AUC %.3f)", n, as.numeric(auc(r))), fpr = 1 - r$specificities, tpr = r$sensitivities)
})
g_roc <- ggplot(roc_d, aes(fpr, tpr, colour = modelo)) +
  geom_abline(linetype = "dashed", colour = "grey60") + geom_path(linewidth = .9) +
  scale_colour_manual(values = unname(COL[c("morado", "ambar", "azul", "rojo")]), name = NULL) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(title = "Curvas ROC: detección de fallas", x = "Tasa de falsos positivos", y = "Sensibilidad") +
  theme(legend.position = "bottom", legend.text = element_text(size = 9))

nombres <- c(velocidad_rpm = "Velocidad", par_Nm = "Par", temp_aire_K = "Temp. aire",
             temp_proc_K = "Temp. proceso", desgaste_min = "Desgaste", variante = "Variante",
             potencia_W = "Potencia", delta_T_K = "ΔT", carga_desg = "Desgaste × par")
g_imp <- imp |> filter(tarea != "Detección de fallas, variables físicas (RF)") |>
  mutate(variable = nombres[variable]) |>
  ggplot(aes(imp_rel, fct_reorder(variable, imp_rel, .fun = max), fill = tarea)) +
  geom_col(position = position_dodge(width = .75), width = .7) +
  scale_fill_manual(values = unname(COL[c("ambar", "azul")]), name = NULL) +
  labs(title = "Importancia de variables (Random Forest)", x = "Importancia relativa (máximo = 100)", y = NULL) +
  theme(legend.position = "bottom", legend.direction = "vertical")

g_abl <- ablacion |> filter(entrada_eliminada != "Ninguno (modelo completo)") |>
  ggplot(aes(cambio_F1, fct_reorder(entrada_eliminada, cambio_F1, .desc = TRUE),
             fill = cambio_F1 < -0.05)) +
  geom_col(width = .6) + geom_vline(xintercept = 0, colour = "grey40") +
  scale_fill_manual(values = c(`TRUE` = COL[["rojo"]], `FALSE` = COL[["verde"]]),
                    labels = c(`TRUE` = "Indispensable", `FALSE` = "Prescindible"), name = NULL) +
  labs(title = "Cambio del F1 al eliminar cada entrada", x = "Cambio en F1 (prueba)", y = NULL) +
  theme(legend.position = "bottom")

fig((g_res | g_roc) / (g_imp | g_abl), "f3_modelado", 13, 10.5)

sink(file.path(DIR_TAB, "99_sessionInfo.txt"))
cat("Ejecucion:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "| semilla:", SEMILLA, "\n\n"); print(sessionInfo())
sink()
cat("\nProyecto final completado. Resultados en output/final/ y data/processed/\n")
