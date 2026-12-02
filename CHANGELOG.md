# Registro de cambios

## v3.0-final — Entrega final del proyecto integrador

- Nuevo script consolidado `R/Proyecto_Final_EquipoXX.R` con los cuatro bloques del reporte: caracterización (U1), inferencia (U2), modelado predictivo (U3) y propuesta de optimización.
- Modelado: regresión lineal múltiple, regresión con término físico 1/ω, Random Forest y Gradient Boosting para el par; regresión logística, Random Forest y Gradient Boosting para la detección de fallas, con RMSE, MAE, R², AUC y F1.
- Variables derivadas (potencia, ΔT, desgaste × par), prueba de eliminación de sensores y evaluación de umbrales de alerta.
- Datos procesados versionados en `data/processed/datos_procesados.csv`.
- Reporte final en `docs/`.

## v2.0-avance2 — Análisis inferencial y pruebas de hipótesis

- Nuevo script autocontenido `R/Proyecto_Avance2_EquipoXX.R`.
- Intervalos de confianza (95 %) de parámetros operacionales e intervalo de predicción del desgaste al fallar.
- Verificación de independencia por autocorrelación; corrección del IC del gradiente térmico por tamaño de muestra efectivo y por medias por lotes.
- H1: prueba t de una muestra y equivalencia TOST del gradiente térmico.
- H2: prueba t de Welch del desgaste en ciclos con y sin falla, con Mann-Whitney como contraste.
- H3: ANOVA del desgaste por modo de falla, con Levene, Shapiro-Wilk, ANOVA de Welch, Kruskal-Wallis y Games-Howell.
- H4: ANOVA del par por variante de producto, con Tukey y efecto mínimo detectable.
- Proyecto renombrado de `avance1-eda` a `proyecto-integrador-ing2603`.
- Los datos crudos (`data/raw/ai4i2020.csv`, público y de 0.5 MB) pasan a versionarse para que una clonación del repositorio sea ejecutable de inmediato.

## v1.0-avance1 — EDA y detección de outliers

- Estructura reproducible del proyecto, carga y depuración.
- Descriptivos, regla 1.5 × RIC, puntaje z, QQ-plots y validación física de atípicos.
