# =============================================================================
# 02_limpieza_union.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 3. Limpieza y unión de datos (wrangling)
# Qué hace : - Lee los módulos 200, 300 y 500 de la ENAHO 2019–2023
#            - Los une a nivel persona (left join desde el módulo 500)
#            - Filtra Puno, residentes habituales, ocupados y ocupinf no NA
#            - Construye la variable objetivo `informal` y las predictoras
#            - Reporta los casos perdidos en cada filtro y el % de NA
#            No imputa: los NA se tratan en la receta de modelado (04).
# Lee      : data/raw/<año>/<código>-Modulo<NN>/Enaho01[a|A]-<año>-<módulo>.csv
# Guarda   : data/processed/puno_ocupados.csv
#            data/processed/diccionario_variables.md
#            outputs/tablas/limpieza_flujo_casos.csv
#            outputs/tablas/limpieza_porcentaje_na.csv
# =============================================================================

library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(readr)
library(stringr)
source(here("R", "00_utilidades.R"))

anios  <- as.character(2019:2023)
llaves <- c("anio", "conglome", "vivienda", "hogar", "codperso")

# -----------------------------------------------------------------------------
# 1. Lectura (solo las columnas necesarias; todo como texto)
# -----------------------------------------------------------------------------
# OJO fuga: NO se leen emplpsec, p510a1, p511a ni p558a* (construyen ocupinf).
cols_500 <- c("conglome", "vivienda", "hogar", "codperso", "ubigeo", "estrato",
              "ocu500", "ocupinf", "fac500a", "p507", "p510", "p506r4",
              "p512a", "i513t")
cols_200 <- c("conglome", "vivienda", "hogar", "codperso",
              "p203", "p204", "p205", "p206", "p207", "p208a", "p209")
cols_300 <- c("conglome", "vivienda", "hogar", "codperso", "p300a", "p301a")

leer_modulo <- function(modulo, cols) {
  map_dfr(anios, \(a) leer_enaho(ubicar_modulo(a, modulo), cols) |>
            mutate(anio = a, .before = 1))
}

m500 <- leer_modulo("500", cols_500)
m200 <- leer_modulo("200", cols_200)
m300 <- leer_modulo("300", cols_300)

# Las llaves deben identificar a una sola persona en cada módulo
stopifnot(
  !anyDuplicated(m500[llaves]),
  !anyDuplicated(m200[llaves]),
  !anyDuplicated(m300[llaves])
)

# -----------------------------------------------------------------------------
# 2. Tamaño del hogar (desde el módulo 200, antes de filtrar personas)
#    Criterio del INEI para "miembros del hogar" (mieperho): residentes
#    habituales, sin trabajadores del hogar (p203 = 8), pensionistas (9)
#    ni registros de panel no presentes (0).
# -----------------------------------------------------------------------------
es_residente <- function(p204, p205, p206) {
  (p204 == "1" & p205 == "2") | (p204 == "2" & p206 == "1")
}

hogares <- m200 |>
  filter(es_residente(p204, p205, p206) %in% TRUE,
         !p203 %in% c("0", "8", "9")) |>
  count(anio, conglome, vivienda, hogar, name = "tamano_hogar")

# -----------------------------------------------------------------------------
# 3. Unión y filtros, registrando cuántos casos quedan en cada paso
# -----------------------------------------------------------------------------
flujo <- tibble(paso = character(), n = integer())
registrar <- function(datos, paso) {
  force(datos)  # evalúa primero los pasos anteriores del pipe (evaluación diferida)
  flujo <<- add_row(flujo, paso = paso, n = nrow(datos))
  datos
}

base <- m500 |>
  registrar("Módulo 500, 2019–2023 (todas las regiones)") |>
  filter(substr(ubigeo, 1, 2) == "21") |>
  registrar("Puno (ubigeo empieza con 21)") |>
  left_join(m200, by = llaves) |>
  left_join(m300, by = llaves) |>
  left_join(hogares, by = c("anio", "conglome", "vivienda", "hogar")) |>
  filter(es_residente(p204, p205, p206) %in% TRUE) |>
  registrar("Residentes habituales") |>
  filter(ocu500 == "1") |>
  registrar("Ocupados (ocu500 == 1)") |>
  filter(!is.na(ocupinf)) |>
  registrar("ocupinf no NA")

flujo <- flujo |>
  mutate(perdidos = lag(n) - n,
         pct_perdido = round(100 * perdidos / lag(n), 1))

# -----------------------------------------------------------------------------
# 4. Construcción de variables
# -----------------------------------------------------------------------------
# Códigos de "missing value" del INEI -> NA
na_si <- function(x, codigos) if_else(x %in% codigos, NA_character_, x)

puno <- base |>
  mutate(
    # --- Objetivo: "informal" PRIMER nivel (yardstick lo toma como evento) ---
    informal = factor(if_else(ocupinf == "1", "informal", "formal"),
                      levels = c("informal", "formal")),

    # --- Demográficas (módulo 200) ---
    sexo = factor(case_when(p207 == "1" ~ "hombre", p207 == "2" ~ "mujer"),
                  levels = c("hombre", "mujer")),
    edad = as.integer(na_si(p208a, "99")),
    estado_civil = factor(
      case_when(
        p209 == "6"                  ~ "soltero",
        p209 %in% c("1", "2")        ~ "conviviente_casado",
        p209 %in% c("3", "4", "5")   ~ "separado_divorciado_viudo"),
      levels = c("soltero", "conviviente_casado", "separado_divorciado_viudo")),
    jefe_hogar = as.integer(p203 == "1"),

    # --- Educación (módulo 300) ---
    lengua_materna = factor(
      case_when(
        p300a == "1" ~ "quechua",
        p300a == "2" ~ "aimara",
        p300a == "4" ~ "castellano",
        is.na(p300a) | p300a == "99" ~ NA_character_,
        TRUE ~ "otra"),               # otra nativa, extranjera, lengua de señas...
      levels = c("castellano", "quechua", "aimara", "otra")),
    # p301a: 3 = primaria incompleta (el diccionario 2023 lo omite, pero existe);
    #        11 = maestría/doctorado -> sup_univ;
    #        12 = básica especial: no encaja en la escala -> NA (muy pocos casos)
    nivel_educ = factor(
      case_when(
        p301a %in% c("1", "2")       ~ "sin_nivel_inicial",
        p301a %in% c("3", "4")       ~ "primaria",
        p301a %in% c("5", "6")       ~ "secundaria",
        p301a %in% c("7", "8")       ~ "sup_no_univ",
        p301a %in% c("9", "10", "11") ~ "sup_univ"),
      levels = c("sin_nivel_inicial", "primaria", "secundaria",
                 "sup_no_univ", "sup_univ")),

    # --- Geografía ---
    # estrato (diccionario 2019 y 2023): 1–5 = centros poblados de 2 000 a más
    # habitantes (urbano); 6 = 500 a 1 999 hab. y 7–8 = áreas de empadronamiento
    # rural (rural). Es el corte que usa el INEI para el área de residencia.
    area = factor(if_else(as.integer(estrato) <= 5, "urbana", "rural"),
                  levels = c("urbana", "rural")),

    # --- Empleo (módulo 500) ---
    categoria_ocup = factor(
      case_when(
        p507 == "1"            ~ "empleador",
        p507 == "2"            ~ "independiente",
        p507 == "3"            ~ "empleado",
        p507 == "4"            ~ "obrero",
        p507 == "5"            ~ "familiar_no_remunerado",
        p507 %in% c("6", "7")  ~ "otro"),
      levels = c("empleador", "independiente", "empleado", "obrero",
                 "familiar_no_remunerado", "otro")),
    # p510 no se pregunta a patronos, independientes ni TFNR (p507 = 1, 2, 5):
    # ese NA es estructural, no un dato perdido -> "no_asalariado".
    # Tampoco a trabajadores del hogar (p507 = 6), cuyo empleador es un hogar
    # particular -> "privado".
    sector = factor(
      case_when(
        p510 %in% c("1", "2", "3")      ~ "publico",
        p510 %in% c("5", "6", "7")      ~ "privado",
        p507 == "6"                     ~ "privado",
        p507 %in% c("1", "2", "5")      ~ "no_asalariado",
        TRUE ~ NA_character_),
      levels = c("privado", "publico", "no_asalariado")),
    # p512a: 1 hasta 20, 2 de 21 a 50, 3 de 51 a 100, 4 de 101 a 500, 5 más de 500
    tamano_empresa = factor(
      case_when(
        p512a == "1"            ~ "hasta_20",
        p512a %in% c("2", "3")  ~ "21_a_100",
        p512a %in% c("4", "5")  ~ "mas_de_100"),
      levels = c("hasta_20", "21_a_100", "mas_de_100")),
    # p506r4: CIIU rev. 4 de 4 dígitos, viene sin el cero inicial ("111" = 0111)
    division_ciiu = as.integer(substr(str_pad(na_si(p506r4, "9999"), 4, pad = "0"), 1, 2)),
    rama = factor(
      case_when(
        is.na(division_ciiu)          ~ NA_character_,
        division_ciiu <= 3            ~ "agropecuario_pesca",        # 01–03
        division_ciiu <= 9            ~ "mineria",                   # 05–09
        division_ciiu <= 33           ~ "manufactura",               # 10–33
        division_ciiu %in% 41:43      ~ "construccion",              # 41–43
        division_ciiu %in% 45:47      ~ "comercio",                  # 45–47
        division_ciiu %in% c(49:53, 58:63) ~ "transporte_comunicaciones", # H y J
        TRUE                          ~ "servicios"),                # resto (incl. 35–39)
      levels = c("agropecuario_pesca", "mineria", "manufactura", "construccion",
                 "comercio", "transporte_comunicaciones", "servicios")),
    horas_semana = a_numero(i513t),

    anio = as.integer(anio),
    fac500a = a_numero(fac500a)      # SOLO para descriptivos, no es predictora
  ) |>
  select(anio, conglome, vivienda, hogar, codperso, ubigeo, fac500a,
         informal, sexo, edad, estado_civil, jefe_hogar, lengua_materna,
         nivel_educ, area, categoria_ocup, sector, tamano_empresa, rama,
         horas_semana, tamano_hogar)

# Control: ninguna variable de fuga quedó en la base
stopifnot(!any(c("ocupinf", "emplpsec", "p510a1", "p511a") %in% names(puno)),
          !any(startsWith(names(puno), "p558a")))

# -----------------------------------------------------------------------------
# 5. Reportes: flujo de casos, balance y % de NA
# -----------------------------------------------------------------------------
cat("\n=== Casos en cada paso ===\n")
print(flujo, width = Inf)

cat("\n=== Balance de la variable objetivo ===\n")
balance <- puno |>
  group_by(informal) |>
  summarise(n = n(), n_expandido = sum(fac500a)) |>
  mutate(pct_muestra = round(100 * n / sum(n), 1),
         pct_expandido = round(100 * n_expandido / sum(n_expandido), 1)) |>
  select(-n_expandido)
print(balance)

cat("\n=== Balance por año (% informal, muestra) ===\n")
puno |>
  group_by(anio) |>
  summarise(n = n(), pct_informal = round(100 * mean(informal == "informal"), 1)) |>
  print()

na_pct <- puno |>
  summarise(across(everything(), \(x) round(100 * mean(is.na(x)), 2))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_na") |>
  mutate(n_na = round(pct_na * nrow(puno) / 100)) |>
  arrange(desc(pct_na))

cat("\n=== % de NA por variable (sin imputar) ===\n")
print(na_pct, n = Inf)

# -----------------------------------------------------------------------------
# 6. Guardar base y diccionario de variables
# -----------------------------------------------------------------------------
dir.create(here("data", "processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tablas"), recursive = TRUE, showWarnings = FALSE)

write_csv(puno, here("data", "processed", "puno_ocupados.csv"), na = "")
write_csv(flujo, here("outputs", "tablas", "limpieza_flujo_casos.csv"))
write_csv(na_pct, here("outputs", "tablas", "limpieza_porcentaje_na.csv"))

# Diccionario: descripción y origen escritos a mano; categorías y % de NA
# calculados de los datos para que siempre coincidan con el CSV.
descripciones <- tribble(
  ~variable,        ~descripcion,                                         ~origen,
  "anio",           "Año de la encuesta",                                 "Carpeta del año",
  "conglome",       "Conglomerado (llave)",                               "CONGLOME",
  "vivienda",       "Vivienda (llave)",                                   "VIVIENDA",
  "hogar",          "Hogar (llave)",                                      "HOGAR",
  "codperso",       "Persona dentro del hogar (llave)",                   "CODPERSO",
  "ubigeo",         "Ubigeo distrital (21xxxx = Puno)",                   "UBIGEO, mód. 500",
  "fac500a",        "Factor de expansión. SOLO descriptivos, NO predictora", "FAC500A, mód. 500",
  "informal",       "OBJETIVO: empleo informal en la ocupación principal (primer nivel = evento)", "OCUPINF, mód. 500 (1 = informal, 2 = formal)",
  "sexo",           "Sexo",                                               "P207, mód. 200",
  "edad",           "Edad en años cumplidos",                             "P208A, mód. 200 (99 -> NA)",
  "estado_civil",   "Estado civil agrupado",                              "P209, mód. 200 (1–2 conviviente/casado; 3–5 separado/divorciado/viudo; 6 soltero)",
  "jefe_hogar",     "1 = jefe(a) del hogar, 0 = otro",                    "P203 == 1, mód. 200",
  "lengua_materna", "Lengua materna agrupada",                            "P300A, mód. 300 (1 quechua, 2 aimara, 4 castellano, resto otra; 99 -> NA)",
  "nivel_educ",     "Nivel educativo alcanzado agrupado",                 "P301A, mód. 300 (1–2 / 3–4 / 5–6 / 7–8 / 9–11; 12 básica especial y 99 -> NA)",
  "area",           "Área de residencia",                                 "ESTRATO, mód. 500 (1–5 urbana, 6–8 rural)",
  "categoria_ocup", "Categoría ocupacional. Define parcialmente la clase: modelos con y sin ella", "P507, mód. 500 (6 trabajador del hogar y 7 otro -> otro)",
  "sector",         "Para quién trabaja (no_asalariado = no se pregunta)", "P510, mód. 500 (1–3 público; 5–7 privado) + P507 (6 trabajador del hogar -> privado; 1, 2, 5 -> no_asalariado)",
  "tamano_empresa", "Personas que laboran en el negocio o empresa",       "P512A, mód. 500 (1 / 2–3 / 4–5; 9 o vacío -> NA)",
  "rama",           "Rama de actividad agrupada",                         "P506R4 (CIIU rev. 4), mód. 500, por división: 01–03, 05–09, 10–33, 41–43, 45–47, 49–53 y 58–63, resto",
  "horas_semana",   "Horas trabajadas la semana pasada en la ocupación principal (imputadas por el INEI)", "I513T, mód. 500",
  "tamano_hogar",   "Miembros del hogar (residentes habituales sin trabajador del hogar ni pensionista)", "Calculado del mód. 200"
)

categorias <- function(x) {
  if (is.factor(x)) {
    tab <- table(x)
    paste0(names(tab), " (", tab, ")", collapse = "; ")
  } else if (is.numeric(x) && n_distinct(x, na.rm = TRUE) > 2) {
    sprintf("numérica: mín. %s, mediana %s, máx. %s",
            format(min(x, na.rm = TRUE)), format(median(x, na.rm = TRUE)),
            format(max(x, na.rm = TRUE)))
  } else if (is.numeric(x)) {
    tab <- table(x)
    paste0(names(tab), " (", tab, ")", collapse = "; ")
  } else {
    "texto (identificador)"
  }
}

diccionario <- descripciones |>
  mutate(categorias = map_chr(variable, \(v) categorias(puno[[v]])),
         pct_na = map_dbl(variable, \(v) round(100 * mean(is.na(puno[[v]])), 1)))

md <- c(
  "# Diccionario de variables: `puno_ocupados.csv`",
  "",
  "Trabajadores ocupados (`ocu500 == 1`), residentes habituales, del departamento de Puno,",
  sprintf("ENAHO 2019–2023 (INEI). Una fila por persona: **%s casos**. Generado por `R/02_limpieza_union.R`.",
          format(nrow(puno), big.mark = " ")),
  "",
  "Al leer el CSV, volver a declarar los factores con el orden de niveles de esta tabla",
  "(en `informal`, **\"informal\" es el primer nivel** porque yardstick lo toma como evento).",
  "Las celdas vacías son NA: no se imputó nada en este paso.",
  "",
  "Variables excluidas por **fuga** (construyen `ocupinf`): `emplpsec`, `p510a1`, `p511a`, `p558a1`–`p558a5`.",
  "",
  "| Variable | Descripción | Origen en la ENAHO | Categorías (n) | % NA |",
  "|---|---|---|---|---|",
  with(diccionario, sprintf("| `%s` | %s | %s | %s | %s |",
                            variable, descripcion, origen, categorias, pct_na))
)
writeLines(md, here("data", "processed", "diccionario_variables.md"), useBytes = TRUE)

message("\n✔ Guardado: data/processed/puno_ocupados.csv (", nrow(puno), " filas, ",
        ncol(puno), " columnas)")
message("✔ Guardado: data/processed/diccionario_variables.md")
