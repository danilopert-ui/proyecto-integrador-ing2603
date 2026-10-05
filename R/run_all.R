# =============================================================================
# run_all.R — Ejecución completa y reproducible del análisis
# Uso: abrir avance1-eda.Rproj en RStudio y ejecutar  source("R/run_all.R")
# =============================================================================

# --- Arranque -----------------------------------------------------------------
# Este bloque NO puede depender de ningun paquete externo: instala lo minimo
# antes de que cualquier script use here::here() o el tidyverse.
PAQUETES <- c("here", "readr", "dplyr", "tidyr", "ggplot2", "knitr")

.faltantes <- PAQUETES[!(PAQUETES %in% rownames(installed.packages()))]
if (length(.faltantes) > 0) {
  message("Instalando paquetes faltantes: ", paste(.faltantes, collapse = ", "))
  install.packages(.faltantes, repos = "https://cloud.r-project.org")
}

.aun_faltan <- PAQUETES[!(PAQUETES %in% rownames(installed.packages()))]
if (length(.aun_faltan) > 0) {
  stop("No se pudieron instalar: ", paste(.aun_faltan, collapse = ", "),
       "\nInstalalos manualmente y vuelve a ejecutar este script.", call. = FALSE)
}

# Con el .Rproj abierto, el directorio de trabajo ya es la raiz del proyecto,
# asi que esta ruta relativa funciona aunque here aun no este cargado.
if (!file.exists("R/00_setup.R")) {
  stop("Ejecuta este script con el proyecto avance1-eda.Rproj abierto en RStudio.\n",
       "Directorio de trabajo actual: ", getwd(), call. = FALSE)
}

t0 <- Sys.time()

message("\n========== AVANCE 1 : EDA Y DETECCION DE OUTLIERS ==========\n")

source("R/00_setup.R")
source(here::here("R", "01_carga.R"))
source(here::here("R", "02_depuracion.R"))
source(here::here("R", "03_descriptivos.R"))
source(here::here("R", "04_outliers.R"))
source(here::here("R", "05_qqplots.R"))
source(here::here("R", "06_validacion_fisica.R"))

# --- Registro de sesión para trazabilidad ------------------------------------
sink(here::here("output", "tables", "99_sessionInfo.txt"))
cat("Ejecucion:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("Semilla  :", SEMILLA, "\n\n")
print(sessionInfo())
sink()

message(sprintf("\n========== PROCESO COMPLETADO en %.1f s ==========",
                as.numeric(difftime(Sys.time(), t0, units = "secs"))))
message("Tablas  -> output/tables/")
message("Figuras -> output/figs/")
