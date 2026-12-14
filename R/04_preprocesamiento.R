# =============================================================================
# 04_preprocesamiento.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 5. Preprocesamiento
# Qué hace : - Partición entrenamiento/prueba 80/20 estratificada por `informal`
#            - Validación cruzada de 5 pliegues estratificada (entrenamiento)
#            - Recetas para dos escenarios de predictoras ("completo" y
#              "sin_p507") y tres variantes (árboles, dummies, submuestreo)
#            - Conjunto de métricas para clases desbalanceadas
#            Las recetas se guardan SIN entrenar (sin prep): cada modelo las
#            ajusta dentro de la validación cruzada, así no hay fuga de
#            información de los pliegues de validación ni del test.
# Lee      : data/processed/puno_ocupados.csv
# Guarda   : outputs/modelos/preparacion.rds
#            outputs/tablas/prepro_resumen_recetas.csv
# =============================================================================

library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(readr)
library(rsample)
library(recipes)
library(themis)
library(yardstick)

set.seed(2026)

# -----------------------------------------------------------------------------
# 0. Lectura: reconstruir factores con su orden de niveles
# -----------------------------------------------------------------------------
niveles <- list(
  informal       = c("informal", "formal"),          # "informal" = evento
  sexo           = c("hombre", "mujer"),
  estado_civil   = c("soltero", "conviviente_casado", "separado_divorciado_viudo"),
  lengua_materna = c("castellano", "quechua", "aimara", "otra"),
  nivel_educ     = c("sin_nivel_inicial", "primaria", "secundaria",
                     "sup_no_univ", "sup_univ"),
  area           = c("urbana", "rural"),
  categoria_ocup = c("empleador", "independiente", "empleado", "obrero",
                     "familiar_no_remunerado", "otro"),
  sector         = c("privado", "publico", "no_asalariado"),
  tamano_empresa = c("hasta_20", "21_a_100", "mas_de_100"),
  rama           = c("agropecuario_pesca", "mineria", "manufactura",
                     "construccion", "comercio", "transporte_comunicaciones",
                     "servicios")
)

puno <- read_csv(here("data", "processed", "puno_ocupados.csv"),
                 col_types = cols(.default = col_character()), na = "") |>
  mutate(across(c(anio, edad, jefe_hogar, tamano_hogar), as.integer),
         across(c(fac500a, horas_semana), as.numeric))
for (v in names(niveles)) puno[[v]] <- factor(puno[[v]], levels = niveles[[v]])

stopifnot(levels(puno$informal)[1] == "informal")

# -----------------------------------------------------------------------------
# 1. Partición 80/20 estratificada por la variable objetivo
# -----------------------------------------------------------------------------
split <- initial_split(puno, prop = 0.8, strata = informal)
train <- training(split)
test  <- testing(split)

# -----------------------------------------------------------------------------
# 2. Validación cruzada de 5 pliegues estratificada (solo entrenamiento)
# -----------------------------------------------------------------------------
folds <- vfold_cv(train, v = 5, strata = informal)

# -----------------------------------------------------------------------------
# 3. Roles de las columnas
# -----------------------------------------------------------------------------
# Identificadores: se conservan para rastrear casos, pero no son predictoras.
ids <- c("conglome", "vivienda", "hogar", "codperso", "ubigeo")
# fac500a: factor de expansión, solo para descriptivos.
# anio: no aporta (V de Cramér con el objetivo = 0,02 en el EDA).
no_predictoras <- c("fac500a", "anio")

# Escenarios de predictoras
#   completo : todas las predictoras
#   sin_p507 : sin categoria_ocup NI sector. La categoría "no_asalariado" de
#              sector es exactamente p507 ∈ {1, 2, 5}: si se deja sector, la
#              información de p507 vuelve a entrar al modelo.
predictoras_completo <- c("sexo", "edad", "estado_civil", "jefe_hogar",
                          "lengua_materna", "nivel_educ", "area",
                          "categoria_ocup", "sector", "tamano_empresa", "rama",
                          "horas_semana", "tamano_hogar")
escenarios <- list(
  completo = predictoras_completo,
  sin_p507 = setdiff(predictoras_completo, c("categoria_ocup", "sector"))
)

# -----------------------------------------------------------------------------
# 4. Recetas
# -----------------------------------------------------------------------------
# Base común: rol de cada columna + imputación + niveles nuevos/raros.
#   - step_impute_mode: tamano_empresa (22 NA), nivel_educ (3) y
#     lengua_materna (1) se imputan con la moda, sin categoría propia para NA.
#     La moda se calcula en cada pliegue de entrenamiento, no en todo el train.
#   - step_novel: si en un pliegue aparece un nivel no visto, no rompe.
#   - step_other(0.01): agrupa niveles con < 1 % de casos en "other"
#     (p. ej. lengua_materna "otra", con 14 casos).
receta_base <- function(predictoras) {
  excluidas <- setdiff(predictoras_completo, predictoras)

  rec <- recipe(train) |>
    update_role(informal, new_role = "outcome") |>
    update_role(all_of(predictoras), new_role = "predictor") |>
    update_role(all_of(ids), new_role = "id") |>
    update_role(all_of(no_predictoras), new_role = "descriptiva")

  if (length(excluidas) > 0) {
    rec <- rec |> update_role(all_of(excluidas), new_role = "excluida")
  }

  rec |>
    step_impute_mode(tamano_empresa, nivel_educ, lengua_materna) |>
    step_novel(all_nominal_predictors()) |>
    step_other(all_nominal_predictors(), threshold = 0.01)
}

# rec_arboles: sin dummies (rpart, ranger y bagging manejan factores)
rec_arboles <- function(predictoras) receta_base(predictoras)

# rec_dummies: para logística y xgboost. Se normalizan las numéricas antes de
# crear las dummies, para que las dummies queden en 0/1.
rec_dummies <- function(predictoras) {
  receta_base(predictoras) |>
    step_normalize(all_numeric_predictors()) |>
    step_dummy(all_nominal_predictors()) |>
    step_zv(all_predictors())
}

# rec_downsample: árboles + submuestreo de la clase mayoritaria. themis aplica
# el submuestreo SOLO al entrenar (skip = TRUE): los pliegues de validación y
# el test conservan el desbalance real.
rec_downsample <- function(predictoras) {
  rec_arboles(predictoras) |>
    step_downsample(informal, under_ratio = 1, seed = 2026)
}

recetas <- map(escenarios, \(p) list(
  arboles    = rec_arboles(p),
  dummies    = rec_dummies(p),
  downsample = rec_downsample(p)
))

# -----------------------------------------------------------------------------
# 5. Métricas
# -----------------------------------------------------------------------------
# Con "informal" como PRIMER nivel, yardstick lo toma como clase evento:
#   - sens (sensibilidad) = recall de los INFORMALES (casi siempre alto)
#   - spec (especificidad) = recall de los FORMALES: la proporción de
#     trabajadores formales que el modelo detecta. Es la clase minoritaria
#     (~9 %) y la que importa: un modelo que diga "todos informales" tiene
#     accuracy ~0,90 pero spec = 0.
#   - bal_accuracy = (sens + spec) / 2: castiga ignorar a los formales.
#   - roc_auc y pr_auc no dependen del umbral de 0,5. pr_auc se calcula para
#     el evento (informal), por eso su piso ya es ~0,90; leerla con cuidado.
#   - f_meas: F1 de la clase evento (informal).
#   - accuracy: solo como referencia; engaña con clases desbalanceadas.
metricas <- metric_set(roc_auc, pr_auc, bal_accuracy, sens, spec, f_meas, accuracy)

# -----------------------------------------------------------------------------
# 6. Verificación: tamaños, balance y prep()/bake() de cada receta
# -----------------------------------------------------------------------------
balance <- function(d, conjunto) {
  d |> count(informal) |>
    mutate(conjunto = conjunto, pct = round(100 * n / sum(n), 1), .before = 1)
}

cat("\n=== Tamaños ===\n")
cat("Total:", nrow(puno), "| Entrenamiento:", nrow(train), "| Prueba:", nrow(test), "\n")

cat("\n=== Balance de la clase ===\n")
bind_rows(balance(puno, "total"), balance(train, "entrenamiento"),
          balance(test, "prueba")) |> print()

cat("\n=== Pliegues de validación cruzada (formales por pliegue de evaluación) ===\n")
folds |>
  mutate(n_analisis = map_int(splits, \(s) nrow(analysis(s))),
         n_evaluacion = map_int(splits, \(s) nrow(assessment(s))),
         formales_eval = map_int(splits, \(s) sum(assessment(s)$informal == "formal"))) |>
  select(id, n_analisis, n_evaluacion, formales_eval) |>
  print()

verificar <- function(receta, escenario, variante) {
  rec_prep <- prep(receta, training = train)
  horneado_train <- bake(rec_prep, new_data = NULL)   # con submuestreo si aplica
  horneado_test  <- bake(rec_prep, new_data = test)   # nunca se submuestrea
  predictoras <- rec_prep$term_info |> filter(role == "predictor") |> pull(variable)
  tibble(
    escenario, variante,
    n_predictoras    = length(predictoras),
    n_train_horneado = nrow(horneado_train),
    formales_train   = sum(horneado_train$informal == "formal"),
    n_test_horneado  = nrow(horneado_test),
    na_train         = sum(is.na(horneado_train[predictoras])),
    na_test          = sum(is.na(horneado_test[predictoras])),
    predictoras      = paste(predictoras, collapse = ", ")
  )
}

resumen_recetas <- imap_dfr(recetas, \(lista, esc)
  imap_dfr(lista, \(rec, var) verificar(rec, esc, var)))

cat("\n=== prep()/bake() de cada receta ===\n")
print(select(resumen_recetas, -predictoras), width = Inf)

cat("\n=== Predictoras resultantes por receta ===\n")
walk(seq_len(nrow(resumen_recetas)), \(i) {
  cat("\n--", resumen_recetas$escenario[i], "/", resumen_recetas$variante[i], "--\n")
  cat(strwrap(resumen_recetas$predictoras[i], width = 90, prefix = "   "), sep = "\n")
})

stopifnot(all(resumen_recetas$na_train == 0), all(resumen_recetas$na_test == 0))
stopifnot(!any(grepl("categoria_ocup|sector",
                     filter(resumen_recetas, escenario == "sin_p507")$predictoras)))

# -----------------------------------------------------------------------------
# 7. Guardar todo para los scripts 05–07
# -----------------------------------------------------------------------------
dir.create(here("outputs", "modelos"), recursive = TRUE, showWarnings = FALSE)
preparacion <- list(
  split      = split,
  folds      = folds,
  recetas    = recetas,      # recetas$<escenario>$<arboles|dummies|downsample>
  metricas   = metricas,
  escenarios = escenarios,
  niveles    = niveles,
  semilla    = 2026
)
saveRDS(preparacion, here("outputs", "modelos", "preparacion.rds"))
write_csv(resumen_recetas, here("outputs", "tablas", "prepro_resumen_recetas.csv"))

message("\n✔ Guardado: outputs/modelos/preparacion.rds")
message("  Uso: prep <- readRDS(here('outputs', 'modelos', 'preparacion.rds'))")
