# =============================================================================
# 00_utilidades.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : Funciones de apoyo (se cargan con source() desde los demás scripts)
# Qué hace : - ubicar_modulo(): encuentra el archivo de un módulo/año con su
#              nombre real (Enaho01-AAAA-200.csv, Enaho01A-AAAA-300.csv, ...)
#            - leer_enaho(): lee un CSV de la ENAHO detectando el separador
#              (coma hasta 2024, punto y coma en 2025) y la codificación latin1
#            - ubicar_diccionario() / etiquetas_diccionario(): extraen del
#              diccionario PDF del INEI la descripción y los códigos de una
#              variable (los CSV no traen etiquetas, a diferencia de los .dta)
# Lee      : data/raw/<año>/<código>-Modulo<NN>/
# Guarda   : nada
# =============================================================================

library(here)
library(readr)

# Estructura real de data/raw/ (tal como la entrega el INEI, formato CSV):
#   data/raw/<año>/<código>-Modulo<NN>/Enaho01[a|A]-<año>-<módulo>.csv
#   data/raw/<año>/<código>-Modulo<NN>/Diccionario*.pdf
# Códigos de encuesta del INEI (verificados con las carpetas descargadas):
codigos_inei <- c(
  "2018" = 634, "2019" = 687, "2020" = 737, "2021" = 759,
  "2022" = 784, "2023" = 906, "2024" = 966, "2025" = 1031
)

# Módulo del portal (NN) -> sufijo del archivo
modulos <- c("02" = "200", "03" = "300", "05" = "500")

# -----------------------------------------------------------------------------
# Ubicar el archivo de datos de un año y módulo (NA si no existe)
# -----------------------------------------------------------------------------
ubicar_modulo <- function(anio, modulo) {
  # El nombre cambia de mayúsculas entre años (Enaho01a / Enaho01A), y el
  # módulo 300 trae además un archivo 300A que NO es el que buscamos.
  patron <- sprintf("^enaho01a?-%s-%s\\.(csv|dta)$", anio, modulo)
  encontrados <- list.files(here("data", "raw", anio), pattern = patron,
                            recursive = TRUE, full.names = TRUE,
                            ignore.case = TRUE)
  if (length(encontrados) == 0) return(NA_character_)
  encontrados[1]
}

# -----------------------------------------------------------------------------
# Leer un CSV de la ENAHO
#   cols: nombres de variables en minúscula; NULL = todas. Las que no existan
#         en el archivo se ignoran (se reportan aparte con nombres_enaho()).
#   Todo se lee como texto para conservar ceros a la izquierda (ubigeo,
#   conglome, vivienda...). Los blancos " " del INEI se vuelven NA.
# -----------------------------------------------------------------------------
detectar_separador <- function(ruta) {
  cabecera <- readLines(ruta, n = 1, encoding = "latin1", warn = FALSE)
  if (lengths(regmatches(cabecera, gregexpr(";", cabecera))) >
      lengths(regmatches(cabecera, gregexpr(",", cabecera)))) ";" else ","
}

nombres_enaho <- function(ruta) {
  if (grepl("\\.dta$", ruta, ignore.case = TRUE)) {
    return(tolower(names(haven::read_dta(ruta, n_max = 0))))
  }
  sep <- detectar_separador(ruta)
  cabecera <- readLines(ruta, n = 1, encoding = "latin1", warn = FALSE)
  tolower(trimws(strsplit(cabecera, sep, fixed = TRUE)[[1]]))
}

leer_enaho <- function(ruta, cols = NULL) {
  if (grepl("\\.dta$", ruta, ignore.case = TRUE)) {
    d <- haven::read_dta(ruta)
    names(d) <- tolower(names(d))
    if (!is.null(cols)) d <- d[, intersect(cols, names(d))]
    return(d)
  }
  sep <- detectar_separador(ruta)
  originales <- trimws(strsplit(
    readLines(ruta, n = 1, encoding = "latin1", warn = FALSE), sep, fixed = TRUE
  )[[1]])
  seleccion <- if (is.null(cols)) originales else
    originales[tolower(originales) %in% cols]

  d <- read_delim(
    ruta, delim = sep,
    col_types  = cols(.default = col_character()),
    col_select = all_of(seleccion),
    locale     = locale(encoding = "latin1"),
    na         = c("", " ", "NA"),
    trim_ws    = TRUE,
    progress   = FALSE
  )
  names(d) <- tolower(names(d))
  d
}

# Texto -> número. El CSV de 2025 usa coma decimal ("150,2981") y los
# anteriores punto ("150.2981"); esta función acepta ambos.
a_numero <- function(x) as.numeric(sub(",", ".", x, fixed = TRUE))

# -----------------------------------------------------------------------------
# Diccionario PDF del INEI: descripción y códigos de una variable
# -----------------------------------------------------------------------------
ubicar_diccionario <- function(anio, modulo_portal) {
  carpeta <- list.dirs(here("data", "raw", anio), recursive = FALSE)
  carpeta <- carpeta[grepl(sprintf("Modulo%s$", modulo_portal), carpeta)]
  if (length(carpeta) == 0) return(NA_character_)
  pdf <- list.files(carpeta[1], pattern = "^diccionario.*\\.pdf$",
                    ignore.case = TRUE, full.names = TRUE)
  if (length(pdf) == 0) NA_character_ else pdf[1]
}

leer_lineas_pdf <- function(ruta_pdf) {
  unlist(strsplit(pdftools::pdf_text(ruta_pdf), "\n"))
}

# Devuelve el bloque de texto del diccionario de `variable` (o NULL).
# En el diccionario cada variable empieza en una línea con el formato
#   NOMBRE   ancho   decimales   tipo(N/C)   descripción
etiquetas_diccionario <- function(lineas, variable) {
  inicio_var <- "^\\s*[A-Za-z][A-Za-z0-9_$]*\\s+\\d+\\s+\\d+\\s+[NCnc]\\s"
  i <- grep(sprintf("^\\s*%s\\s+\\d+\\s+\\d+\\s+[NCnc]\\s", toupper(variable)),
            lineas)
  if (length(i) == 0) return(NULL)
  i <- i[1]
  siguientes <- grep(inicio_var, lineas)
  fin <- siguientes[siguientes > i][1]
  if (is.na(fin) || fin - i > 40) fin <- min(i + 40, length(lineas) + 1)
  bloque <- trimws(lineas[i:(fin - 1)])
  # Quita las líneas de encabezado/pie de página del PDF que caen en medio
  ruido <- paste0("^$|^Diccionario de Datos|^Encuesta Nacional de Hogares|",
                  "^Archivo\\s*:|^Variable\\s+Tama|^NOMBRE\\s+TAMA|^VARIABLE\\s+Ñ?O|^\\d+$")
  bloque[!grepl(ruido, bloque, ignore.case = FALSE)]
}

# Códigos numéricos que el diccionario declara en un bloque (sin "Missing")
codigos_bloque <- function(bloque) {
  lineas <- bloque[-1]
  lineas <- lineas[grepl("^\\d+\\.?\\s", lineas) & !grepl("missing", lineas, ignore.case = TRUE)]
  as.integer(sub("^(\\d+).*", "\\1", lineas))
}
