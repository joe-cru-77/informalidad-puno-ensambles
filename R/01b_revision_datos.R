# =============================================================================
# 01b_revision_datos.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 1. Obtención de datos (revisión)
# Qué hace : Revisa los CSV de la ENAHO antes de unirlos:
#            - filas y columnas de cada archivo (año x módulo)
#            - registros de Puno (ubigeo que empieza con "21")
#            - variables de la lista que faltan en cada archivo
#            - módulo 500: ocupados de Puno (ocu500 == 1) según ocupinf
#            - etiquetas de ocupinf, ocu500, p507, p512a, p300a y p301a,
#              tomadas del diccionario PDF (los CSV no traen etiquetas)
#            - cruces de ocupinf con las variables que la construyen (fuga)
# Lee      : data/raw/<año>/<código>-Modulo<NN>/Enaho01[a]-<año>-<módulo>.csv
#            data/raw/<año>/<código>-Modulo<NN>/Diccionario*.pdf
# Guarda   : outputs/tablas/revision_archivos.csv
#            outputs/tablas/revision_presencia_variables.csv
#            outputs/tablas/revision_ocupinf_puno.csv
#            outputs/tablas/revision_fuga_ocupinf.csv
#            outputs/tablas/revision_codigos_puno.csv
# =============================================================================

library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(readr)
source(here("R", "00_utilidades.R"))

anios <- as.character(2019:2025)

# -----------------------------------------------------------------------------
# 1. Variables que esperamos en cada módulo (en minúscula)
# -----------------------------------------------------------------------------
llaves <- c("conglome", "vivienda", "hogar", "codperso", "ubigeo")

esperadas <- list(
  "200" = c(llaves, "p203", "p204", "p205", "p206", "p207", "p208a", "p209",
            "estrato", "facpob07"),
  "300" = c(llaves, "p300a", "p301a"),
  "500" = c(llaves, "ocu500", "ocupinf", "emplpsec", "p507", "p506r4", "p512a",
            "i513t", "p513t", "fac500a", "estrato",
            # variables que CONSTRUYEN ocupinf (fuga): solo verificamos que existen
            "p510", "p510a1", "p511a", "p558a5")
)

# -----------------------------------------------------------------------------
# 2. Inventario de archivos con su nombre real
# -----------------------------------------------------------------------------
archivos <- expand_grid(anio = anios, modulo = names(esperadas)) |>
  mutate(ruta = map2_chr(anio, modulo, ubicar_modulo))

if (any(is.na(archivos$ruta))) {
  warning("Faltan archivos; corre R/01_descarga.R:\n",
          paste(archivos$anio[is.na(archivos$ruta)],
                archivos$modulo[is.na(archivos$ruta)], collapse = "\n"))
}
archivos <- filter(archivos, !is.na(ruta))

# -----------------------------------------------------------------------------
# 3. Filas, columnas, registros de Puno y variables faltantes
# -----------------------------------------------------------------------------
revisar_archivo <- function(anio, modulo, ruta) {
  nombres <- nombres_enaho(ruta)
  faltantes <- setdiff(esperadas[[modulo]], nombres)
  ubigeo <- leer_enaho(ruta, "ubigeo")$ubigeo

  tibble(
    anio, modulo,
    archivo    = basename(ruta),
    separador  = detectar_separador(ruta),
    n_filas    = length(ubigeo),
    n_columnas = length(nombres),
    n_puno     = sum(substr(ubigeo, 1, 2) == "21", na.rm = TRUE),
    faltantes  = if (length(faltantes) == 0) "-" else paste(faltantes, collapse = ", ")
  )
}

revision <- pmap_dfr(archivos, revisar_archivo)

cat("\n=== 1. Archivos: filas, columnas, Puno y variables faltantes ===\n")
print(revision, n = Inf, width = Inf)

# Presencia de cada variable esperada por año (para ver cambios de nombre)
presencia <- archivos |>
  mutate(nombres = map(ruta, nombres_enaho)) |>
  mutate(esperada = map(modulo, \(m) esperadas[[m]])) |>
  select(anio, modulo, nombres, esperada) |>
  unnest(esperada) |>
  mutate(presente = map2_lgl(esperada, nombres, \(v, n) v %in% n)) |>
  select(anio, modulo, variable = esperada, presente) |>
  pivot_wider(names_from = anio, values_from = presente)

cat("\n=== 2. Variables ausentes en algún año (TRUE = presente) ===\n")
print(filter(presencia, if_any(all_of(anios), \(x) !x)), n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 4. Módulo 500: ocupados de Puno según ocupinf
# -----------------------------------------------------------------------------
cols_500 <- c(llaves, "ocu500", "ocupinf", "fac500a", "p507", "p510a1",
              "p511a", "p512a", "p558a5")

# Todos los registros de Puno del módulo 500 (se usan también en la sección 5)
puno_500 <- archivos |>
  filter(modulo == "500") |>
  mutate(datos = map(ruta, \(r) leer_enaho(r, cols_500))) |>
  select(anio, datos) |>
  unnest(datos) |>
  filter(substr(ubigeo, 1, 2) == "21") |>
  mutate(fac500a = a_numero(fac500a))   # 2025 viene con coma decimal

base_500 <- filter(puno_500, ocu500 == "1")

if (!"ocupinf" %in% names(base_500)) base_500$ocupinf <- NA_character_

ocupinf_puno <- base_500 |>
  mutate(ocupinf = case_when(
    ocupinf == "1" ~ "1 Informal",
    ocupinf == "2" ~ "2 Formal",
    is.na(ocupinf) ~ "NA (variable ausente o vacía)"
  )) |>
  group_by(anio, ocupinf) |>
  summarise(n = n(), n_expandido = sum(fac500a, na.rm = TRUE), .groups = "drop") |>
  group_by(anio) |>
  mutate(
    pct_muestra   = round(100 * n / sum(n), 1),
    pct_expandido = round(100 * n_expandido / sum(n_expandido), 1),
    ocupados_puno = sum(n)
  ) |>
  ungroup() |>
  select(-n_expandido)

cat("\n=== 3. Ocupados de Puno (ocu500 == 1) según ocupinf ===\n")
print(ocupinf_puno, n = Inf, width = Inf)

# Tamaño de muestra acumulado (solo años con ocupinf observado)
cat("\n=== 4. Muestra acumulada de ocupados de Puno con ocupinf ===\n")
base_500 |>
  filter(!is.na(ocupinf)) |>
  count(anio, ocupinf) |>
  pivot_wider(names_from = ocupinf, values_from = n, names_prefix = "ocupinf_") |>
  arrange(desc(anio)) |>
  mutate(acum_total  = cumsum(ocupinf_1 + ocupinf_2),
         acum_formal = cumsum(ocupinf_2)) |>
  print(n = Inf)

# -----------------------------------------------------------------------------
# 5. Etiquetas desde el diccionario PDF
#    Se muestra el último año donde aparece cada variable y se avisa si la
#    descripción/códigos cambian respecto de los demás años.
# -----------------------------------------------------------------------------
etiquetas_buscadas <- list(
  "05" = c("ocupinf", "ocu500", "p507", "p512a"),
  "03" = c("p300a", "p301a")
)

diccionarios <- expand_grid(anio = anios, mod_portal = names(etiquetas_buscadas)) |>
  mutate(pdf = map2_chr(anio, mod_portal, ubicar_diccionario)) |>
  filter(!is.na(pdf)) |>
  mutate(lineas = map(pdf, leer_lineas_pdf))

# Se comparan entre años los CÓDIGOS declarados (no el texto, que cambia de
# formato cada año: "1." vs "1", tildes, signos de interrogación...)
firma <- function(b) paste(codigos_bloque(b), collapse = ",")

cat("\n=== 5. Etiquetas (diccionario del INEI) ===\n")
for (mp in names(etiquetas_buscadas)) {
  dic_mod <- filter(diccionarios, mod_portal == mp) |> arrange(desc(anio))
  for (v in etiquetas_buscadas[[mp]]) {
    bloques <- map(dic_mod$lineas, \(l) etiquetas_diccionario(l, v))
    names(bloques) <- dic_mod$anio
    con_dato <- bloques[!map_lgl(bloques, is.null)]
    cat("\n--", v, "--\n")
    if (length(con_dato) == 0) {
      cat("   (no aparece en ningún diccionario)\n")
      next
    }
    cat("   Diccionario", names(con_dato)[1], ":\n")
    cat(paste0("     ", con_dato[[1]]), sep = "\n")
    sin_dato <- setdiff(dic_mod$anio, names(con_dato))
    if (length(sin_dato) > 0) cat("   No aparece en:", paste(sort(sin_dato), collapse = ", "), "\n")
    firmas <- map_chr(con_dato, firma)
    distintos <- names(con_dato)[firmas != firmas[1]]
    if (length(distintos) > 0) {
      for (a in sort(distintos)) {
        cat("   ⚠ Códigos declarados en", a, ":", firmas[[a]],
            "| en", names(con_dato)[1], ":", firmas[1], "\n")
      }
    } else {
      cat("   Mismos códigos declarados en todos los diccionarios.\n")
    }
  }
}

# Códigos que realmente aparecen en los datos de Puno (el diccionario a veces
# omite o agrega categorías; los datos mandan)
puno_300 <- archivos |>
  filter(modulo == "300") |>
  mutate(datos = map(ruta, \(r) leer_enaho(r, c("ubigeo", "p300a", "p301a")))) |>
  select(anio, datos) |>
  unnest(datos) |>
  filter(substr(ubigeo, 1, 2) == "21")

codigos_observados <- bind_rows(
  puno_500 |> select(anio, ocu500),
  base_500 |> select(anio, ocupinf, p507, p512a),   # solo ocupados
  puno_300 |> select(anio, p300a, p301a)
) |>
  pivot_longer(-anio, names_to = "variable", values_to = "codigo",
               values_drop_na = TRUE) |>
  count(variable, codigo, anio) |>
  pivot_wider(names_from = anio, values_from = n, values_fill = 0) |>
  arrange(variable, as.integer(codigo))

cat("\n=== 5b. Códigos observados en Puno por año (n de registros) ===\n")
cat("(ocu500: todo el módulo 500; ocupinf, p507, p512a: ocupados;",
    "p300a, p301a: todo el módulo 300)\n")
print(codigos_observados, n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 6. Fuga: % de informales según las variables que construyen ocupinf
#    (si una categoría tiene 0 % o 100 % de informales, la variable "revela"
#    la respuesta y no debe usarse como predictora)
# -----------------------------------------------------------------------------
fuga <- base_500 |>
  filter(!is.na(ocupinf)) |>
  mutate(asalariado = p507 %in% c("3", "4", "6")) |>
  select(anio, ocupinf, asalariado, p507, p510a1, p511a, p558a5) |>
  pivot_longer(c(p507, p510a1, p511a, p558a5),
               names_to = "variable", values_to = "codigo") |>
  # p510a1 solo aplica a patronos/independientes; p511a a asalariados
  filter(!(variable == "p510a1" & is.na(codigo)),
         !(variable == "p511a" & (!asalariado | is.na(codigo)))) |>
  mutate(codigo = replace_na(codigo, "NA")) |>
  group_by(variable, codigo) |>
  summarise(n = n(), pct_informal = round(100 * mean(ocupinf == "1"), 1),
            .groups = "drop")

cat("\n=== 6. Fuga: % informal por categoría (ocupados de Puno, años con ocupinf) ===\n")
print(fuga, n = Inf)

# -----------------------------------------------------------------------------
# 7. Guardar resultados
# -----------------------------------------------------------------------------
dir.create(here("outputs", "tablas"), recursive = TRUE, showWarnings = FALSE)
write_csv(revision,     here("outputs", "tablas", "revision_archivos.csv"))
write_csv(presencia,    here("outputs", "tablas", "revision_presencia_variables.csv"))
write_csv(ocupinf_puno, here("outputs", "tablas", "revision_ocupinf_puno.csv"))
write_csv(fuga,         here("outputs", "tablas", "revision_fuga_ocupinf.csv"))
write_csv(codigos_observados, here("outputs", "tablas", "revision_codigos_puno.csv"))
message("\n✔ Tablas guardadas en outputs/tablas/")
