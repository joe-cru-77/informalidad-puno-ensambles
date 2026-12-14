# =============================================================================
# 05_modelos_base_bagging.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 6. Modelos de línea base y bagging
# Qué hace : Entrena con validación cruzada de 5 pliegues, en los escenarios
#            "completo" y "sin_p507":
#              - Línea base: regresión logística (glm) y árbol de decisión
#                (rpart, tuneado).
#              - Bagging: bagged trees (baguette, 50 árboles) y Random Forest
#                (ranger, 500 árboles, tuneado). En el escenario completo se
#                prueba además RF con submuestreo de la clase mayoritaria.
#            Guarda las predicciones de validación cruzada (control_stack_*)
#            para usarlas después en el stacking (script 07).
# Lee      : outputs/modelos/preparacion.rds
# Guarda   : outputs/modelos/res_base_bagging.rds
#            outputs/tablas/cv_base_bagging.csv
#            outputs/figuras/cv_base_bagging.png
# Nota     : cada sección "# ---- n. ... ----" se puede correr por separado en
#            Positron (Ctrl+Enter sobre la sección).
# =============================================================================

# ---- 0. Paquetes y datos de la preparación ----
library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(readr)
library(ggplot2)
library(rsample)
library(recipes)
library(themis)
library(parsnip)
library(workflows)
library(tune)
library(dials)
library(workflowsets)
library(yardstick)
library(baguette)
library(stacks)
library(future)

set.seed(2026)

prep     <- readRDS(here("outputs", "modelos", "preparacion.rds"))
folds    <- prep$folds          # 5 pliegues estratificados del entrenamiento
recetas  <- prep$recetas        # recetas$<escenario>$<arboles|dummies|downsample>
metricas <- prep$metricas       # roc_auc, pr_auc, bal_accuracy, sens, spec, f_meas, accuracy

# Recordatorio: "informal" es el primer nivel => clase evento.
#   sens = recall de los informales; spec = recall de los FORMALES.

# ---- 1. Especificación de los modelos ----
# Línea base 1: regresión logística (sin hiperparámetros)
mod_logistica <- logistic_reg() |>
  set_engine("glm") |>
  set_mode("classification")

# Línea base 2: un solo árbol de decisión. Se tunean:
#   cost_complexity: penalización por complejidad (poda)
#   tree_depth     : profundidad máxima
#   min_n          : casos mínimos en un nodo para dividirlo
mod_arbol <- decision_tree(cost_complexity = tune(), tree_depth = tune(),
                           min_n = tune()) |>
  set_engine("rpart") |>
  set_mode("classification")

# Bagging: 50 árboles, cada uno entrenado con una muestra bootstrap; la
# predicción final promedia sus probabilidades (reduce la varianza).
mod_bagging <- bag_tree() |>
  set_engine("rpart", times = 50) |>
  set_mode("classification")

# Random Forest: bagging + sorteo de `mtry` variables candidatas en cada
# división, lo que descorrelaciona los árboles. Se tunean mtry y min_n.
# num.threads = 1 porque el paralelismo va por pliegues (sección 3).
mod_rf <- rand_forest(mtry = tune(), min_n = tune(), trees = 500) |>
  set_engine("ranger", importance = "impurity", num.threads = 1) |>
  set_mode("classification")

# ---- 2. Conjunto de workflows (workflowsets) ----
# Cada workflow = receta + modelo. cross = FALSE empareja por posición.
# La logística usa la receta con dummies; los árboles, la receta sin dummies.
conjunto_escenario <- function(esc, con_downsample = FALSE) {
  r <- recetas[[esc]]
  preproc <- list(r$dummies, r$arboles, r$arboles, r$arboles)
  modelos <- list(mod_logistica, mod_arbol, mod_bagging, mod_rf)
  nombres <- c("logistica", "arbol", "bagging", "rf")
  if (con_downsample) {
    preproc <- c(preproc, list(r$downsample))
    modelos <- c(modelos, list(mod_rf))
    nombres <- c(nombres, "rf_downsample")
  }
  names(preproc) <- paste(esc, nombres, sep = "__")
  names(modelos) <- rep("m", length(modelos))
  workflow_set(preproc = preproc, models = modelos, cross = FALSE) |>
    mutate(wflow_id = sub("_m$", "", wflow_id))
}

wf_set <- bind_rows(
  conjunto_escenario("completo", con_downsample = TRUE),
  conjunto_escenario("sin_p507")
)
wf_set |> select(wflow_id) |> print(n = Inf)

# ---- 3. Entrenamiento con validación cruzada (en paralelo) ----
# control_stack_grid() guarda las predicciones de cada pliegue y el workflow:
# es lo que necesita `stacks` para el stacking. Los workflows sin
# hiperparámetros (logística, bagging) se evalúan con fit_resamples y el
# mismo control.
# grid = 15: 15 combinaciones de hiperparámetros (diseño de llenado de
# espacio) para el árbol y el Random Forest. mtry se acota automáticamente
# al número de predictoras de cada receta.
n_workers <- max(1, min(8, parallel::detectCores() - 2))
plan(multisession, workers = n_workers)

t0 <- Sys.time()
res_base_bagging <- wf_set |>
  workflow_map(
    fn        = "tune_grid",
    resamples = folds,
    grid      = 15,
    metrics   = metricas,
    control   = control_stack_grid(),
    seed      = 2026,
    verbose   = TRUE
  )
plan(sequential)
tiempo <- difftime(Sys.time(), t0, units = "mins")
message(sprintf("Tiempo de entrenamiento: %.1f min con %d procesos", tiempo, n_workers))

# ---- 4. Guardar los resultados (para comparación y stacking) ----
dir.create(here("outputs", "modelos"), recursive = TRUE, showWarnings = FALSE)
saveRDS(res_base_bagging, here("outputs", "modelos", "res_base_bagging.rds"),
        compress = "xz")

# ---- 5. Métricas de CV del mejor ajuste de cada modelo ----
# Mejor ajuste = combinación de hiperparámetros con mayor roc_auc media en CV
# (no depende del umbral 0,5). Para ese ajuste se reportan todas las métricas.
etiquetas_modelo <- c(
  logistica     = "Regresión logística",
  arbol         = "Árbol de decisión",
  bagging       = "Bagged trees",
  rf            = "Random Forest",
  rf_downsample = "Random Forest + submuestreo"
)

mejor_ajuste <- function(id) {
  res <- extract_workflow_set_result(res_base_bagging, id)
  mejor <- select_best(res, metric = "roc_auc")
  collect_metrics(res) |>
    semi_join(mejor, by = ".config") |>
    mutate(wflow_id = id, hiperparametros = {
      h <- select(mejor, -.config)
      if (ncol(h) == 0) "-" else
        paste(names(h), signif(unlist(h), 3), sep = " = ", collapse = "; ")
    })
}

cv_largo <- map_dfr(res_base_bagging$wflow_id, mejor_ajuste) |>
  separate_wider_delim(wflow_id, delim = "__", names = c("escenario", "modelo")) |>
  mutate(familia = if_else(modelo %in% c("logistica", "arbol"),
                           "Línea base", "Bagging"),
         modelo_etq = factor(etiquetas_modelo[modelo], levels = etiquetas_modelo))

metricas_tabla <- c("roc_auc", "bal_accuracy", "sens", "spec", "accuracy")

cv_tabla <- cv_largo |>
  filter(.metric %in% metricas_tabla) |>
  mutate(.metric = factor(.metric, levels = metricas_tabla),
         valor = sprintf("%.3f ± %.3f", mean, std_err)) |>
  arrange(escenario, modelo_etq, .metric) |>
  select(escenario, familia, modelo = modelo_etq, hiperparametros, .metric, valor) |>
  pivot_wider(names_from = .metric, values_from = valor)

# Versión numérica (media y error estándar en columnas) para el CSV
cv_csv <- cv_largo |>
  filter(.metric %in% metricas_tabla) |>
  select(escenario, familia, modelo, hiperparametros, metrica = .metric,
         media = mean, error_estandar = std_err, n_pliegues = n) |>
  arrange(escenario, modelo, metrica)
write_csv(cv_csv, here("outputs", "tablas", "cv_base_bagging.csv"))

cat("\n=== Validación cruzada (5 pliegues): media ± error estándar ===\n")
cat("    spec = recall de los FORMALES (clase minoritaria); umbral 0,5\n\n")
print(cv_tabla, n = Inf, width = Inf)

# ---- 6. Figura comparativa: roc_auc y bal_accuracy por modelo ----
tinta   <- "#191919"
tinta_2 <- "#666666"
colores_escenario <- c(completo = "#257de0", sin_p507 = "#f47230")

tema <- theme_minimal(base_size = 11) +
  theme(
    plot.title          = element_text(face = "bold", colour = tinta, size = 13),
    plot.subtitle       = element_text(colour = tinta_2, margin = margin(b = 8)),
    plot.caption        = element_text(colour = tinta_2, size = 8, hjust = 0),
    axis.text           = element_text(colour = tinta_2),
    axis.title          = element_text(colour = tinta_2),
    strip.text          = element_text(face = "bold", colour = tinta, hjust = 0),
    panel.grid.major.y  = element_blank(),
    panel.grid.major.x  = element_line(colour = "#e7e7e7", linewidth = 0.3),
    panel.grid.minor    = element_blank(),
    legend.position     = "top",
    legend.justification = "left",
    legend.title        = element_blank(),
    plot.title.position = "plot",
    plot.caption.position = "plot"
  )

d_fig <- cv_largo |>
  filter(.metric %in% c("roc_auc", "bal_accuracy")) |>
  mutate(metrica = factor(.metric, levels = c("roc_auc", "bal_accuracy"),
                          labels = c("AUC-ROC", "Exactitud balanceada (umbral 0,5)")),
         escenario = factor(escenario, levels = c("completo", "sin_p507"),
                            labels = c("completo", "sin_p507")),
         modelo_etq = factor(modelo_etq, levels = rev(etiquetas_modelo)))

# group invertido: así "completo" queda arriba, en el mismo orden que la leyenda
g <- ggplot(d_fig, aes(x = mean, y = modelo_etq, colour = escenario,
                       group = forcats::fct_rev(escenario))) +
  geom_errorbar(aes(xmin = mean - std_err, xmax = mean + std_err),
                orientation = "y", width = 0, linewidth = 0.8,
                position = position_dodge(width = 0.5)) +
  geom_point(size = 2.8, position = position_dodge(width = 0.5)) +
  facet_wrap(~ metrica, scales = "free_x") +
  scale_colour_manual(values = colores_escenario,
                      labels = c(completo = "Escenario completo",
                                 sin_p507 = "Sin categoría ocupacional (p507)")) +
  scale_x_continuous(labels = scales::label_number(accuracy = 0.01,
                                                   decimal.mark = ",")) +
  labs(title = "Línea base y bagging: desempeño en validación cruzada",
       subtitle = "Media ± error estándar en 5 pliegues; mejor ajuste de cada modelo según AUC-ROC",
       x = NULL, y = NULL,
       caption = "Fuente: INEI – ENAHO 2019–2023. Ocupados residentes de Puno (entrenamiento, n = 8 138).") +
  tema

ggsave(here("outputs", "figuras", "cv_base_bagging.png"), g, width = 9,
       height = 4.8, dpi = 300, bg = "white", device = ragg::agg_png)

message("\n✔ Guardado: outputs/modelos/res_base_bagging.rds")
message("✔ Guardado: outputs/tablas/cv_base_bagging.csv")
message("✔ Guardado: outputs/figuras/cv_base_bagging.png")
