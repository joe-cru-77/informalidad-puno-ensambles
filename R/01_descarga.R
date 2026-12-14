# =============================================================================
# 01_descarga.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 1. Obtención de datos
# Qué hace : Verifica que estén los módulos 02 (miembros del hogar), 03
#            (educación) y 05 (empleo e ingresos) de la ENAHO anual en
#            data/raw/<año>/. Si un módulo ya existe (con su nombre real del
#            INEI) no descarga nada; si falta, lo descarga del portal en formato
#            CSV y lo descomprime con la misma estructura de carpetas.
# Lee      : data/raw/ y, solo si falta algo, el portal del INEI
#            (https://proyectos.inei.gob.pe/microdatos/)
# Guarda   : data/raw/<año>/<código>-Modulo<NN>/Enaho01[a]-<año>-<módulo>.csv
#            (+ diccionario PDF y fichas que vienen en el zip)
# Nota     : data/raw/ NO se sube a GitHub (ver .gitignore).
# =============================================================================

library(here)
source(here("R", "00_utilidades.R"))   # codigos_inei, modulos, ubicar_modulo()

options(timeout = 900)  # los zips pesan decenas de MB; evita cortes por tiempo

# Años del estudio (ver CLAUDE.md, sección 5): 2019–2023, los únicos en los
# que la ENAHO publica `ocupinf`. 2024 y 2025 no la traen.
anios <- as.character(2019:2023)

# Patrón de URL del portal. Se usa CSV porque es el formato de los archivos
# que ya están en data/raw/ (para .dta, cambiar "CSV" por "STATA").
url_base <- "https://proyectos.inei.gob.pe/iinei/srienaho/descarga/CSV"

# -----------------------------------------------------------------------------
# Función: si el módulo no está en data/raw/<año>/, descargarlo y descomprimirlo
# -----------------------------------------------------------------------------
obtener_modulo <- function(anio, mod_portal, mod_archivo) {
  existente <- ubicar_modulo(anio, mod_archivo)
  if (!is.na(existente)) {
    message("✔ Ya existe: ", sub(paste0(here(), "/"), "", existente),
            " (no se descarga)")
    return(invisible(existente))
  }

  codigo <- codigos_inei[[anio]]
  if (is.null(codigo) || is.na(codigo)) {
    message("✖ Sin código de encuesta para ", anio,
            ". Descarga el módulo ", mod_portal, " a mano desde el portal.")
    return(invisible(NA_character_))
  }

  url <- sprintf("%s/%s-Modulo%s.zip", url_base, codigo, mod_portal)
  zip_tmp <- tempfile(fileext = ".zip")
  message("↓ Descargando ", anio, " módulo ", mod_portal, " desde ", url)
  download.file(url, zip_tmp, mode = "wb", quiet = TRUE)

  # El zip ya trae la carpeta <código>-Modulo<NN>/
  dir_anio <- here("data", "raw", anio)
  dir.create(dir_anio, recursive = TRUE, showWarnings = FALSE)
  unzip(zip_tmp, exdir = dir_anio)
  unlink(zip_tmp)

  descargado <- ubicar_modulo(anio, mod_archivo)
  if (is.na(descargado)) {
    stop("No se encontró el archivo del módulo ", mod_archivo,
         " después de descomprimir el zip de ", anio)
  }
  message("✔ Guardado: ", descargado)
  invisible(descargado)
}

# -----------------------------------------------------------------------------
# Ejecutar para todos los años y módulos
# -----------------------------------------------------------------------------
for (anio in anios) {
  for (mod_portal in names(modulos)) {
    obtener_modulo(anio, mod_portal, modulos[[mod_portal]])
  }
}

# -----------------------------------------------------------------------------
# Verificación final
# -----------------------------------------------------------------------------
inventario <- expand.grid(anio = anios, modulo = unname(modulos),
                          stringsAsFactors = FALSE)
inventario$archivo <- mapply(function(a, m) basename(ubicar_modulo(a, m)),
                             inventario$anio, inventario$modulo)
message("\nArchivos de datos disponibles en data/raw/:")
print(inventario[order(inventario$anio, inventario$modulo), ], row.names = FALSE)
