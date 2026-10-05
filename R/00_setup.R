# =============================================================================
# 00_setup.R — Preparación del entorno
# Instala (si falta) y carga los paquetes; define funciones auxiliares.
# =============================================================================

# Se cargan los componentes de tidyverse por separado en lugar del meta-paquete:
# menos dependencias que instalar y el mismo resultado.
paquetes <- c("readr", "dplyr", "tidyr", "ggplot2", "here", "knitr")

instalar_si_falta <- function(pkgs) {
  faltantes <- pkgs[!(pkgs %in% rownames(installed.packages()))]
  if (length(faltantes) > 0) {
    message("Instalando: ", paste(faltantes, collapse = ", "))
    install.packages(faltantes, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pkgs, library, character.only = TRUE))
}

instalar_si_falta(paquetes)

# Carga la configuración del proyecto.
# Se usa here si esta disponible; si no, la ruta relativa del .Rproj.
source(if (requireNamespace("here", quietly = TRUE)) here::here("config.R") else "config.R")

set.seed(SEMILLA)

# --- Tema gráfico unificado ---------------------------------------------------
tema_proyecto <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 2),
      plot.subtitle    = element_text(color = "grey35"),
      strip.text       = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom"
    )
}
theme_set(tema_proyecto())

# --- Funciones auxiliares -----------------------------------------------------

#' Normaliza nombres de columna a snake_case ASCII
#' Sustituye a janitor::clean_names() para no depender de un paquete extra.
limpiar_nombres <- function(x) {
  y <- iconv(x, to = "ASCII//TRANSLIT")
  y <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", y)   # separa camelCase
  y <- gsub("[^A-Za-z0-9]+", "_", y)             # todo lo demas -> guion bajo
  y <- tolower(y)
  y <- gsub("_+", "_", y)
  y <- gsub("^_|_$", "", y)
  make.unique(y, sep = "_")
}

#' Asimetria muestral (estimador sesgado g1, equivalente a moments::skewness)
asimetria <- function(x, na.rm = TRUE) {
  if (na.rm) x <- x[!is.na(x)]
  m <- mean(x)
  mean((x - m)^3) / (mean((x - m)^2))^1.5
}

#' Curtosis NO centrada (b2, equivalente a moments::kurtosis; Normal = 3)
curtosis <- function(x, na.rm = TRUE) {
  if (na.rm) x <- x[!is.na(x)]
  m <- mean(x)
  mean((x - m)^4) / (mean((x - m)^2))^2
}

#' Coeficiente de variación en porcentaje
cv_pct <- function(x, na.rm = TRUE) {
  m <- mean(x, na.rm = na.rm)
  if (is.na(m) || m == 0) return(NA_real_)
  100 * stats::sd(x, na.rm = na.rm) / abs(m)
}

#' Límites de Tukey para un vector numérico
#' @param k factor multiplicador del RIC (1.5 valla interna, 3.0 externa)
limites_tukey <- function(x, k = 1.5, na.rm = TRUE) {
  q <- stats::quantile(x, probs = c(0.25, 0.75), na.rm = na.rm, type = 7)
  ric <- q[[2]] - q[[1]]
  list(
    q1       = q[[1]],
    q3       = q[[2]],
    ric      = ric,
    inferior = q[[1]] - k * ric,
    superior = q[[2]] + k * ric
  )
}

#' Marca TRUE los valores fuera de las vallas de Tukey
es_outlier_tukey <- function(x, k = 1.5) {
  lim <- limites_tukey(x, k = k)
  x < lim$inferior | x > lim$superior
}

#' Puntaje z estándar
puntaje_z <- function(x) {
  (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
}

#' Guarda un ggplot con los parámetros del proyecto
guardar_fig <- function(plot, nombre, ancho = ANCHO_FIG, alto = ALTO_FIG) {
  ruta <- here::here("output", "figs", paste0(nombre, ".png"))
  ggsave(ruta, plot = plot, width = ancho, height = alto, dpi = DPI_FIG, bg = "white")
  message("Figura guardada: ", ruta)
  invisible(ruta)
}

#' Guarda una tabla en CSV dentro de output/tables
guardar_tabla <- function(df, nombre) {
  ruta <- here::here("output", "tables", paste0(nombre, ".csv"))
  readr::write_csv(df, ruta)
  message("Tabla guardada: ", ruta)
  invisible(ruta)
}

message("Entorno listo. Sistema: ", SISTEMA$nombre)
