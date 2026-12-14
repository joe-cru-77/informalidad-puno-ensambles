# =============================================================================
# ejecutar_todo.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Qué hace : Corre en orden los scripts R/01b a R/07 con source(), cada uno en
#            un entorno limpio, y mide el tiempo de cada uno.
#            - Si data/raw/ no tiene los CSV de la ENAHO, avisa y empieza desde
#              R/04_preprocesamiento.R con data/processed/puno_ocupados.csv
#              (que sí está en el repositorio).
#            - Se puede elegir el script inicial a mano:
#                Rscript ejecutar_todo.R 05     (empieza en R/05_...)
#              o en Positron: desde <- "05" y luego source("ejecutar_todo.R").
# Lee      : data/raw/ o data/processed/, según el punto de partida
# Guarda   : lo que guarda cada script (outputs/, data/processed/)
# Nota     : R/01_descarga.R no se corre aquí; úsalo si quieres bajar los
#            datos crudos del INEI antes de empezar desde 01b.
# =============================================================================

library(here)

scripts <- c(
  "01b" = "01b_revision_datos.R",
  "02"  = "02_limpieza_union.R",
  "03"  = "03_eda.R",
  "04"  = "04_preprocesamiento.R",
  "05"  = "05_modelos_base_bagging.R",
  "06"  = "06_boosting_stacking.R",
  "07"  = "07_evaluacion.R"
)

# ---- 1. Punto de partida ----
args <- commandArgs(trailingOnly = TRUE)
# "desde" puede venir de la terminal o del entorno global (sin modificarlo)
punto <- if (length(args) > 0) args[1] else if (exists("desde", envir = globalenv())) get("desde", envir = globalenv()) else NULL

csv_raw <- list.files(here("data", "raw"), pattern = "\\.csv$", recursive = TRUE,
                      ignore.case = TRUE)
hay_raw <- length(csv_raw) > 0
hay_processed <- file.exists(here("data", "processed", "puno_ocupados.csv"))

if (is.null(punto)) {
  if (hay_raw) {
    punto <- "01b"
  } else if (hay_processed) {
    message("⚠ data/raw/ no tiene los CSV de la ENAHO.\n",
            "  Se empieza desde R/04_preprocesamiento.R con data/processed/puno_ocupados.csv.\n",
            "  Para rehacer la limpieza, descarga los datos con R/01_descarga.R.")
    punto <- "04"
  } else {
    stop("No hay datos: faltan data/raw/ y data/processed/puno_ocupados.csv. ",
         "Corre primero R/01_descarga.R.")
  }
}
punto <- as.character(punto)
if (nchar(punto) == 1) punto <- paste0("0", punto)
if (!punto %in% names(scripts)) {
  stop("Punto de partida no válido: '", punto, "'. Usa uno de: ",
       paste(names(scripts), collapse = ", "))
}
if (match(punto, names(scripts)) <= match("02", names(scripts)) && !hay_raw) {
  stop("Los scripts 01b y 02 necesitan los CSV de data/raw/. ",
       "Corre R/01_descarga.R o empieza desde 03 o 04.")
}

a_correr <- scripts[match(punto, names(scripts)):length(scripts)]
message("Se correrán ", length(a_correr), " scripts: ",
        paste(names(a_correr), collapse = ", "), "\n")

# ---- 2. Correr cada script y medir el tiempo ----
tiempos <- data.frame(script = character(), minutos = numeric())
inicio_total <- Sys.time()

for (s in a_correr) {
  message(strrep("=", 70), "\n▶ ", s, "\n", strrep("=", 70))
  inicio <- Sys.time()
  # Entorno nuevo para cada script: no comparten objetos entre sí
  source(here("R", s), local = new.env(parent = globalenv()), encoding = "UTF-8")
  min_s <- as.numeric(difftime(Sys.time(), inicio, units = "mins"))
  tiempos <- rbind(tiempos, data.frame(script = s, minutos = round(min_s, 1)))
  message(sprintf("✔ %s terminado en %.1f min\n", s, min_s))
}

# ---- 3. Resumen ----
total <- as.numeric(difftime(Sys.time(), inicio_total, units = "mins"))
message(strrep("=", 70), "\nResumen de tiempos\n", strrep("=", 70))
print(tiempos, row.names = FALSE)
message(sprintf("\nTiempo total: %.1f min", total))
