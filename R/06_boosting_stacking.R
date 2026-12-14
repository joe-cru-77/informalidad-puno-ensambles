# =============================================================================
# 06_boosting_stacking.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 7. Boosting, voting y stacking
# Qué hace : - Boosting con validación cruzada de 5 pliegues (mismos pliegues
#              que el script 05), en los escenarios "completo" y "sin_p507":
#                * XGBoost (gradient boosting) tuneado, con early stopping.
#                * C5.0 con boosting (estilo AdaBoost: reponderación de casos).
#                * XGBoost con submuestreo (solo escenario completo).
#            - Voting suave (escenario completo): promedio de probabilidades
#              de la logística, Random Forest y XGBoost.
#            - Stacking (escenario completo): metamodelo lasso sobre las
#              predicciones de CV de logística, árbol, bagged trees, RF y
#              XGBoost; pesos de los miembros y ajuste final (fit_members).
#            - Tabla y figura de CV con TODOS los modelos.
# Lee      : outputs/modelos/preparacion.rds
#            outputs/modelos/res_base_bagging.rds
# Guarda   : outputs/modelos/res_boosting_stacking.rds
#            outputs/modelos/stack_final.rds
#            outputs/tablas/cv_todos_modelos.csv
#            outputs/tablas/stacking_pesos.csv
#            outputs/figuras/cv_todos_modelos.png
#            outputs/figuras/stacking_pesos.png
# Nota     : cada sección "# ---- n. ... ----" se puede correr por separado en
#            Positron.
# =============================================================================

# ---- 0. Paquetes y resultados previos ----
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

# Motores que parsnip llama por nombre (set_engine): se declaran aquí para que
# renv los registre en renv.lock y avise si faltan.
stopifnot(requireNamespace("xgboost", quietly = TRUE),
          requireNamespace("C50", quietly = TRUE),
          requireNamespace("glmnet", quietly = TRUE))

set.seed(2026)

prep     <- readRDS(here("outputs", "modelos", "preparacion.rds"))
folds    <- prep$folds          # los MISMOS 5 pliegues del script 05
recetas  <- prep$recetas
metricas <- prep$metricas
niveles_clase <- prep$niveles$informal   # c("informal", "formal"): informal = evento

res_base_bagging <- readRDS(here("outputs", "modelos", "res_base_bagging.rds"))

# Número de predictoras tras la receta con dummies: es el máximo de mtry
n_predictoras <- function(receta) {
  receta |> prep() |> summary() |> filter(role == "predictor") |> nrow()
}

# ---- 1. Especificación de los modelos de boosting ----
# XGBoost (gradient boosting): cada árbol se ajusta al gradiente de la
# pérdida del ensamble anterior; learn_rate controla cuánto aporta cada uno.
# Early stopping: xgboost separa el 15 % del pliegue de análisis como
# validación interna y deja de agregar árboles si la pérdida no mejora en 20
# rondas. Así `trees` es un máximo, no un número fijo.
mod_xgb <- boost_tree(
  trees = tune(), tree_depth = tune(), learn_rate = tune(), min_n = tune(),
  loss_reduction = tune(), sample_size = tune(), mtry = tune(),
  stop_iter = 20
) |>
  set_engine("xgboost", validation = 0.15, nthread = 1) |>
  set_mode("classification")

# C5.0 con boosting (trials): boosting "clásico" estilo AdaBoost. Cada árbol
# nuevo da más peso a los casos mal clasificados por los anteriores y la
# predicción final es un voto ponderado. earlyStopping = FALSE para que se
# usen todos los trials pedidos.
mod_c50 <- boost_tree(trees = tune()) |>
  set_engine("C5.0", earlyStopping = FALSE) |>
  set_mode("classification")

# Receta para XGBoost con submuestreo: dummies (xgboost necesita números) +
# submuestreo de la clase mayoritaria solo al entrenar.
rec_dummies_downsample <- recetas$completo$dummies |>
  step_downsample(informal, under_ratio = 1, seed = 2026)

# ---- 2. Grillas de hiperparámetros ----
# XGBoost: 20 combinaciones con diseño de llenado de espacio. mtry se acota
# al número de predictoras (dummies) de cada escenario.
grilla_xgb <- function(p_max) {
  parameters(
    trees(range = c(100L, 1500L)),
    tree_depth(range = c(2L, 8L)),
    learn_rate(range = c(-2.5, -0.5)),       # log10: 0,003 a 0,32
    min_n(range = c(2L, 40L)),
    loss_reduction(range = c(-6, 1)),        # log10
    sample_prop(range = c(0.5, 1)),
    mtry(range = c(2L, p_max))
  ) |>
    grid_space_filling(size = 20, original = TRUE) |>
    rename(any_of(c(sample_size = "sample_prop")))
}

# C5.0: número de iteraciones de boosting (trials), de 1 (un solo árbol) a 100
grilla_c50 <- tibble(trees = c(1L, 5L, 10L, 20L, 30L, 50L, 75L, 100L))

p_completo <- n_predictoras(recetas$completo$dummies)
p_sin_p507 <- n_predictoras(recetas$sin_p507$dummies)
cat("Predictoras tras dummies: completo =", p_completo,
    "| sin_p507 =", p_sin_p507, "\n")

# ---- 3. Conjunto de workflows de boosting ----
wf_boost <- workflow_set(
  preproc = list(
    completo__xgb            = recetas$completo$dummies,
    completo__c50            = recetas$completo$arboles,
    completo__xgb_downsample = rec_dummies_downsample,
    sin_p507__xgb            = recetas$sin_p507$dummies,
    sin_p507__c50            = recetas$sin_p507$arboles
  ),
  models = list(m = mod_xgb, m = mod_c50, m = mod_xgb, m = mod_xgb, m = mod_c50),
  cross = FALSE
) |>
  mutate(wflow_id = sub("_m$", "", wflow_id)) |>
  option_add(grid = grilla_xgb(p_completo), id = "completo__xgb") |>
  option_add(grid = grilla_xgb(p_completo), id = "completo__xgb_downsample") |>
  option_add(grid = grilla_xgb(p_sin_p507), id = "sin_p507__xgb") |>
  option_add(grid = grilla_c50, id = "completo__c50") |>
  option_add(grid = grilla_c50, id = "sin_p507__c50")

# ---- 4. Entrenamiento con validación cruzada (en paralelo) ----
n_workers <- max(1, min(8, parallel::detectCores() - 2))
plan(multisession, workers = n_workers)

t0 <- Sys.time()
res_boost <- wf_boost |>
  workflow_map(
    fn        = "tune_grid",
    resamples = folds,
    metrics   = metricas,
    control   = control_stack_grid(),
    seed      = 2026,
    verbose   = TRUE
  )
tiempo <- difftime(Sys.time(), t0, units = "mins")
message(sprintf("Tiempo de entrenamiento (boosting): %.1f min con %d procesos",
                tiempo, n_workers))

# ---- 5. Funciones auxiliares: mejor ajuste y métricas por pliegue ----
# Todos los resultados de CV (script 05 + boosting) en un solo workflow set
res_todos <- bind_rows(res_base_bagging, res_boost)

# Predicciones de CV del mejor ajuste (máxima roc_auc media) de un workflow
predicciones_mejor <- function(id) {
  res <- extract_workflow_set_result(res_todos, id)
  collect_predictions(res, summarize = FALSE,
                      parameters = select_best(res, metric = "roc_auc")) |>
    select(id, .row, informal, .pred_informal)
}

# Métricas por pliegue a partir de probabilidades (umbral 0,5) -> media ± EE.
# Se usa para los ensambles armados a mano (voting y stacking), con el mismo
# cálculo que hace tune para los demás modelos.
metricas_por_pliegue <- function(pred) {
  pred |>
    mutate(.pred_class = factor(if_else(.pred_informal >= 0.5, "informal", "formal"),
                                levels = niveles_clase)) |>
    group_by(id) |>
    metricas(truth = informal, .pred_informal, estimate = .pred_class) |>
    group_by(.metric) |>
    summarise(mean = mean(.estimate), std_err = sd(.estimate) / sqrt(n()),
              n = n(), .groups = "drop")
}

# ---- 6. Voting suave (escenario completo) ----
# Promedio simple de las probabilidades de CV de tres modelos de distinta
# naturaleza: logística (lineal), Random Forest (bagging) y XGBoost (boosting).
miembros_voting <- c("completo__logistica", "completo__rf", "completo__xgb")

pred_voting <- map_dfr(miembros_voting, predicciones_mejor, .id = "miembro") |>
  group_by(id, .row, informal) |>
  summarise(.pred_informal = mean(.pred_informal), n_miembros = n(),
            .groups = "drop")
stopifnot(all(pred_voting$n_miembros == length(miembros_voting)),
          nrow(pred_voting) == nrow(training(prep$split)))

cv_voting <- metricas_por_pliegue(pred_voting)

# ---- 7. Stacking (escenario completo) ----
# Candidatos: TODAS las combinaciones de hiperparámetros evaluadas de cada
# modelo (no solo la mejor), con sus predicciones de CV.
candidatos <- c("completo__logistica", "completo__arbol", "completo__bagging",
                "completo__rf", "completo__xgb")

datos_stack <- stacks() |>
  add_candidates(filter(res_todos, wflow_id %in% candidatos))
cat("\nCandidatos en el stack:", ncol(datos_stack) - 1, "columnas de probabilidad\n")

# Metamodelo: regresión logística lasso (mixture = 1) con coeficientes no
# negativos. La penalización se elige por bootstrap (25 remuestras) según
# roc_auc; el lasso deja en cero a los candidatos redundantes.
penalizaciones <- 10^seq(-5, -0.5, length.out = 30)
set.seed(2026)
stack_blend <- datos_stack |>
  blend_predictions(penalty = penalizaciones, mixture = 1,
                    metric = metric_set(roc_auc), times = 25)

penalidad_elegida <- stack_blend$penalty$penalty
cat("Penalización elegida (lasso):", signif(penalidad_elegida, 3), "\n")

# Pesos de los miembros que quedan (coeficientes > 0)
pesos_stack <- generics::tidy(stack_blend$coefs) |>
  filter(term != "(Intercept)", estimate > 0) |>
  mutate(miembro = sub("^\\.pred_(informal|formal)_", "", term),
         clase   = sub("^\\.pred_(informal|formal)_.*$", "\\1", term),
         modelo  = sub("^completo__", "", sub("pre0_mod.*$", "", miembro))) |>
  arrange(desc(estimate)) |>
  select(modelo, miembro, clase, peso = estimate)

cat("\n=== Stacking: miembros con peso > 0 ===\n")
print(pesos_stack, n = Inf)

# Figura de pesos (autoplot de stacks)
g_pesos <- autoplot(stack_blend, type = "weights") +
  scale_fill_manual(
    values = c(logistic_reg = "#257de0", bag_tree = "#f47230",
               rand_forest = "#00b894", boost_tree = "#f2a600",
               decision_tree = "#ee7fac"),
    labels = c(logistic_reg = "Regresión logística", bag_tree = "Bagged trees",
               rand_forest = "Random Forest", boost_tree = "XGBoost",
               decision_tree = "Árbol de decisión")) +
  labs(title = "Stacking: pesos de los miembros (metamodelo lasso)",
       subtitle = "Escenario completo; coeficientes no negativos sobre las probabilidades de CV",
       x = "Coeficiente en el metamodelo", y = "Miembro", fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.title.position = "plot", legend.position = "top")
ggsave(here("outputs", "figuras", "stacking_pesos.png"), g_pesos,
       width = 8, height = 4.5, dpi = 300, bg = "white", device = ragg::agg_png)

# Desempeño en CV del stacking: el metamodelo se ajusta sobre las mismas
# predicciones de CV que se quieren evaluar, así que medirlo sobre ellas sería
# optimista. Se hace "cross-fitting": para cada pliegue k, el lasso (con la
# penalización elegida) se ajusta con los otros 4 pliegues y predice el k.
# stacks ordena las filas del data_stack por clase y luego por .row; se usa
# el mismo orden para saber a qué pliegue pertenece cada fila y se comprueba
# que las probabilidades de la logística coincidan fila por fila.
pliegue_de_fila <- predicciones_mejor("completo__logistica") |>
  arrange(informal, .row)
stopifnot(nrow(pliegue_de_fila) == nrow(datos_stack),
          identical(pliegue_de_fila$informal, datos_stack$informal),
          isTRUE(all.equal(
            datos_stack[[grep("^\\.pred_informal_completo__logistica",
                              names(datos_stack))]],
            pliegue_de_fila$.pred_informal)))
pliegue_de_fila <- select(pliegue_de_fila, .row, id)

x_stack <- as.matrix(select(datos_stack, -informal))
y_stack <- datos_stack$informal          # glmnet modela el 2.º nivel: formal

pred_stacking <- map_dfr(unique(pliegue_de_fila$id), \(k) {
  en_k <- pliegue_de_fila$id == k
  # Se ajusta la ruta completa de penalizaciones (glmnet converge mal con un
  # solo lambda) y se predice en la penalización elegida por stacks.
  meta <- glmnet::glmnet(x_stack[!en_k, ], y_stack[!en_k], family = "binomial",
                         alpha = 1, lambda = sort(penalizaciones, decreasing = TRUE),
                         lower.limits = 0)
  p_formal <- as.numeric(predict(meta, x_stack[en_k, ], type = "response",
                                 s = penalidad_elegida))
  tibble(id = k, .row = pliegue_de_fila$.row[en_k], informal = y_stack[en_k],
         .pred_informal = 1 - p_formal)
})

cv_stacking <- metricas_por_pliegue(pred_stacking)

# Ajuste final de los miembros con peso > 0 sobre todo el entrenamiento.
# En secuencia: son pocos miembros y los procesos paralelos no cargan baguette.
plan(sequential)
t1 <- Sys.time()
stack_final <- fit_members(stack_blend)
message(sprintf("fit_members(): %.1f min",
                difftime(Sys.time(), t1, units = "mins")))

# ---- 8. Guardar resultados ----
saveRDS(list(res_boost        = res_boost,
             pred_voting      = pred_voting,
             cv_voting        = cv_voting,
             stack_blend      = stack_blend,
             pesos_stack      = pesos_stack,
             pred_stacking_cv = pred_stacking,
             cv_stacking      = cv_stacking),
        here("outputs", "modelos", "res_boosting_stacking.rds"), compress = "xz")
saveRDS(stack_final, here("outputs", "modelos", "stack_final.rds"), compress = "xz")
write_csv(pesos_stack, here("outputs", "tablas", "stacking_pesos.csv"))

# ---- 9. Tabla de CV con todos los modelos ----
etiquetas_modelo <- c(
  logistica      = "Regresión logística",
  arbol          = "Árbol de decisión",
  bagging        = "Bagged trees",
  rf             = "Random Forest",
  rf_downsample  = "Random Forest + submuestreo",
  c50            = "C5.0 boosting (AdaBoost)",
  xgb            = "XGBoost",
  xgb_downsample = "XGBoost + submuestreo",
  voting         = "Voting suave (log + RF + XGB)",
  stacking       = "Stacking (lasso)"
)
familias <- c(logistica = "Línea base", arbol = "Línea base",
              bagging = "Bagging", rf = "Bagging", rf_downsample = "Bagging",
              c50 = "Boosting", xgb = "Boosting", xgb_downsample = "Boosting",
              voting = "Ensamble heterogéneo", stacking = "Ensamble heterogéneo")

mejor_ajuste <- function(id) {
  res <- extract_workflow_set_result(res_todos, id)
  mejor <- select_best(res, metric = "roc_auc")
  h <- select(mejor, -.config)
  collect_metrics(res) |>
    semi_join(mejor, by = ".config") |>
    mutate(wflow_id = id,
           hiperparametros = if (ncol(h) == 0) "-" else
             paste(names(h), signif(unlist(h), 3), sep = " = ", collapse = "; ")) |>
    select(wflow_id, hiperparametros, .metric, mean, std_err, n)
}

cv_largo <- bind_rows(
  map_dfr(res_todos$wflow_id, mejor_ajuste),
  mutate(cv_voting, wflow_id = "completo__voting",
         hiperparametros = "promedio de probabilidades"),
  mutate(cv_stacking, wflow_id = "completo__stacking",
         hiperparametros = sprintf("lasso, penalización = %.2g; %d miembros",
                                   penalidad_elegida, n_distinct(pesos_stack$miembro)))
) |>
  separate_wider_delim(wflow_id, delim = "__", names = c("escenario", "modelo")) |>
  mutate(familia    = factor(familias[modelo], levels = unique(familias)),
         modelo_etq = factor(etiquetas_modelo[modelo], levels = etiquetas_modelo))

metricas_tabla <- c("roc_auc", "bal_accuracy", "sens", "spec", "accuracy")

cv_tabla <- cv_largo |>
  filter(.metric %in% metricas_tabla) |>
  mutate(.metric = factor(.metric, levels = metricas_tabla),
         valor = sprintf("%.3f ± %.3f", mean, std_err)) |>
  arrange(escenario, modelo_etq, .metric) |>
  select(escenario, familia, modelo = modelo_etq, .metric, valor) |>
  pivot_wider(names_from = .metric, values_from = valor)

cv_csv <- cv_largo |>
  filter(.metric %in% metricas_tabla) |>
  mutate(.metric = factor(.metric, levels = metricas_tabla)) |>
  arrange(escenario, familia, modelo_etq, .metric) |>
  select(escenario, familia, modelo, modelo_etq, hiperparametros,
         metrica = .metric, media = mean, error_estandar = std_err, n_pliegues = n)
write_csv(cv_csv, here("outputs", "tablas", "cv_todos_modelos.csv"))

cat("\n=== Validación cruzada (5 pliegues), todos los modelos: media ± EE ===\n")
cat("    spec = recall de los FORMALES; umbral 0,5\n\n")
print(cv_tabla, n = Inf, width = Inf)

cat("\n=== Hiperparámetros del mejor ajuste (boosting) ===\n")
cv_largo |> filter(familia == "Boosting") |>
  distinct(escenario, modelo, hiperparametros) |> print(width = Inf)

# ---- 10. Figura comparativa: roc_auc y bal_accuracy de todos los modelos ----
tinta   <- "#191919"
tinta_2 <- "#666666"
colores_escenario <- c(completo = "#257de0", sin_p507 = "#f47230")

d_fig <- cv_largo |>
  filter(.metric %in% c("roc_auc", "bal_accuracy")) |>
  mutate(metrica = factor(.metric, levels = c("roc_auc", "bal_accuracy"),
                          labels = c("AUC-ROC", "Exactitud balanceada (umbral 0,5)")),
         escenario  = factor(escenario, levels = c("completo", "sin_p507")),
         modelo_etq = factor(modelo_etq, levels = rev(etiquetas_modelo)))

g <- ggplot(d_fig, aes(x = mean, y = modelo_etq, colour = escenario,
                       group = forcats::fct_rev(escenario))) +
  geom_errorbar(aes(xmin = mean - std_err, xmax = mean + std_err),
                orientation = "y", width = 0, linewidth = 0.8,
                position = position_dodge(width = 0.55)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.55)) +
  facet_grid(familia ~ metrica, scales = "free", space = "free_y") +
  scale_colour_manual(values = colores_escenario,
                      labels = c(completo = "Escenario completo",
                                 sin_p507 = "Sin categoría ocupacional (p507)")) +
  scale_x_continuous(labels = scales::label_number(accuracy = 0.01,
                                                   decimal.mark = ",")) +
  labs(title = "Todos los modelos: desempeño en validación cruzada",
       subtitle = "Media ± error estándar en 5 pliegues; mejor ajuste de cada modelo según AUC-ROC",
       x = NULL, y = NULL,
       caption = paste("Fuente: INEI – ENAHO 2019–2023. Ocupados residentes de Puno",
                       "(entrenamiento, n = 8 138). Stacking evaluado con cross-fitting del metamodelo.")) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title          = element_text(face = "bold", colour = tinta, size = 13),
    plot.subtitle       = element_text(colour = tinta_2, margin = margin(b = 8)),
    plot.caption        = element_text(colour = tinta_2, size = 8, hjust = 0),
    axis.text           = element_text(colour = tinta_2),
    strip.text.x        = element_text(face = "bold", colour = tinta, hjust = 0),
    strip.text.y        = element_text(face = "bold", colour = tinta_2, angle = 0, hjust = 0),
    panel.grid.major.y  = element_blank(),
    panel.grid.major.x  = element_line(colour = "#e7e7e7", linewidth = 0.3),
    panel.grid.minor    = element_blank(),
    panel.spacing.y     = unit(10, "pt"),
    legend.position     = "top",
    legend.justification = "left",
    legend.title        = element_blank(),
    plot.title.position = "plot",
    plot.caption.position = "plot"
  )

ggsave(here("outputs", "figuras", "cv_todos_modelos.png"), g, width = 10,
       height = 7, dpi = 300, bg = "white", device = ragg::agg_png)

message("\n✔ Guardado: outputs/modelos/res_boosting_stacking.rds")
message("✔ Guardado: outputs/modelos/stack_final.rds")
message("✔ Guardado: outputs/tablas/cv_todos_modelos.csv y stacking_pesos.csv")
message("✔ Guardado: outputs/figuras/cv_todos_modelos.png y stacking_pesos.png")
