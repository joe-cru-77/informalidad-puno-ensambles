# =============================================================================
# 07_evaluacion.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 8. Evaluación final e interpretación
# Qué hace : Es la ÚNICA vez que se usa el conjunto de prueba (20 %).
#            Escenario completo.
#            1. Reentrena los finalistas con su mejor ajuste de CV en todo el
#               entrenamiento (last_fit) y predice el test; voting y stacking
#               se arman con esas predicciones / con stack_final.rds.
#            2. Métricas en el test con IC 95 % por bootstrap (AUC y
#               exactitud balanceada) y comparación con la CV.
#            3. Curvas ROC, precisión-recall de la clase formal y matrices de
#               confusión.
#            4. Ajuste de umbral (probably) con las predicciones de CV de RF:
#               J de Youden, aplicado al test y comparado con el submuestreo.
#            5. Interpretación: importancia por permutación y dependencia
#               parcial (RF y stacking).
#            6. Modelo final.
#            7. Conclusiones en lenguaje sencillo (asociación, no causalidad).
# Lee      : outputs/modelos/preparacion.rds, res_base_bagging.rds,
#            res_boosting_stacking.rds, stack_final.rds
#            outputs/tablas/cv_todos_modelos.csv
# Guarda   : outputs/modelos/modelo_final.rds, res_evaluacion.rds
#            outputs/tablas/test_*.csv
#            outputs/figuras/test_*.png
# Nota     : cada sección "# ---- n. ... ----" se puede correr por separado en
#            Positron.
# =============================================================================

# ---- 0. Paquetes, datos y resultados previos ----
library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(readr)
library(ggplot2)
library(patchwork)
library(rsample)
library(recipes)
library(themis)
library(parsnip)
library(workflows)
library(tune)
library(workflowsets)
library(yardstick)
library(baguette)
library(stacks)
library(probably)
library(DALEX)

stopifnot(requireNamespace("xgboost", quietly = TRUE),
          requireNamespace("C50", quietly = TRUE),
          requireNamespace("ranger", quietly = TRUE))

set.seed(2026)

prep        <- readRDS(here("outputs", "modelos", "preparacion.rds"))
split       <- prep$split
train       <- training(split)
test        <- testing(split)
niveles_cls <- prep$niveles$informal            # c("informal", "formal")
predictoras <- prep$escenarios$completo

res_todos <- bind_rows(
  readRDS(here("outputs", "modelos", "res_base_bagging.rds")),
  readRDS(here("outputs", "modelos", "res_boosting_stacking.rds"))$res_boost
)
stack_final <- readRDS(here("outputs", "modelos", "stack_final.rds"))
cv_todos    <- read_csv(here("outputs", "tablas", "cv_todos_modelos.csv"),
                        show_col_types = FALSE)

cat("Test:", nrow(test), "trabajadores |",
    sum(test$informal == "formal"), "formales (",
    round(100 * mean(test$informal == "formal"), 1), "% )\n")

# Estilo de las figuras (mismo que el resto del proyecto)
tinta   <- "#191919"
tinta_2 <- "#666666"
tema <- theme_minimal(base_size = 11) +
  theme(
    plot.title          = element_text(face = "bold", colour = tinta, size = 13),
    plot.subtitle       = element_text(colour = tinta_2, margin = margin(b = 8)),
    plot.caption        = element_text(colour = tinta_2, size = 8, hjust = 0),
    axis.text           = element_text(colour = tinta_2),
    axis.title          = element_text(colour = tinta_2),
    strip.text          = element_text(face = "bold", colour = tinta, hjust = 0),
    panel.grid.minor    = element_blank(),
    panel.grid.major    = element_line(colour = "#e7e7e7", linewidth = 0.3),
    legend.position     = "top",
    legend.justification = "left",
    legend.title        = element_blank(),
    plot.title.position = "plot",
    plot.caption.position = "plot"
  )
theme_set(tema)
fuente <- "Fuente: INEI – ENAHO 2019–2023. Ocupados residentes de Puno; conjunto de prueba (n = 2 035)."
guardar <- function(g, nombre, ancho = 8, alto = 5) {
  ggsave(here("outputs", "figuras", nombre), g, width = ancho, height = alto,
         dpi = 300, bg = "white", device = ragg::agg_png)
}
coma <- scales::label_number(accuracy = 0.01, decimal.mark = ",")

# ---- 1. Finalistas: reentrenar con el mejor ajuste y predecir el test ----
# last_fit() ajusta el workflow finalizado en TODO el entrenamiento y predice
# el test una sola vez. Los hiperparámetros salen de la CV (máxima roc_auc).
finalistas <- c(
  logistica     = "completo__logistica",
  arbol         = "completo__arbol",
  rf            = "completo__rf",
  rf_downsample = "completo__rf_downsample",
  c50           = "completo__c50",
  xgb           = "completo__xgb"
)

ajustar_final <- function(id) {
  res   <- extract_workflow_set_result(res_todos, id)
  mejor <- select_best(res, metric = "roc_auc")
  extract_workflow(res_todos, id) |>
    finalize_workflow(mejor) |>
    last_fit(split, metrics = metric_set(roc_auc))
}

set.seed(2026)
ajustes <- map(finalistas, ajustar_final)

pred_test <- imap_dfr(ajustes, \(a, nombre)
  collect_predictions(a) |>
    transmute(modelo = nombre, .row, informal, .pred_informal, .pred_formal))

# Voting suave: promedio de probabilidades de logística, RF y XGBoost
pred_voting <- pred_test |>
  filter(modelo %in% c("logistica", "rf", "xgb")) |>
  group_by(.row, informal) |>
  summarise(.pred_informal = mean(.pred_informal),
            .pred_formal = mean(.pred_formal), .groups = "drop") |>
  mutate(modelo = "voting")

# Stacking: el stack ya ajustado (fit_members, script 06) predice el test
pred_stacking <- predict(stack_final, test, type = "prob") |>
  bind_cols(select(test, informal)) |>
  mutate(modelo = "stacking",
         # .row de last_fit = posición en los datos originales (la del split)
         .row = complement(split))

pred_test <- bind_rows(pred_test, pred_voting, pred_stacking) |>
  mutate(.pred_class = factor(if_else(.pred_informal >= 0.5, "informal", "formal"),
                              levels = niveles_cls))

stopifnot(all(count(pred_test, modelo)$n == nrow(test)))

# ---- 2. Ajuste de umbral con las predicciones de CV de RF (sin tocar el test) ----
# El umbral 0,5 favorece a la clase mayoritaria. Con las predicciones de CV
# del RF (mejor ajuste) se busca el umbral sobre P(informal) que maximiza la
# J de Youden = sens + spec - 1. El test NO interviene en la elección.
res_rf  <- extract_workflow_set_result(res_todos, "completo__rf")
pred_cv_rf <- collect_predictions(res_rf, summarize = FALSE,
                                  parameters = select_best(res_rf, metric = "roc_auc"))

umbrales <- seq(0.30, 0.99, by = 0.01)
perf_umbral <- threshold_perf(pred_cv_rf, informal, .pred_informal,
                              thresholds = umbrales,
                              metrics = metric_set(sens, spec, j_index))
umbral_youden <- perf_umbral |>
  filter(.metric == "j_index") |>
  slice_max(.estimate, n = 1, with_ties = FALSE) |>
  pull(.threshold)
cat("\nUmbral óptimo (J de Youden, CV de RF): P(informal) >=", umbral_youden, "\n")

# Aplicarlo a las probabilidades del RF en el test
pred_rf_umbral <- pred_test |>
  filter(modelo == "rf") |>
  mutate(modelo = "rf_umbral",
         .pred_class = make_two_class_pred(.pred_informal, levels = niveles_cls,
                                           threshold = umbral_youden) |>
           as.factor() |> factor(levels = niveles_cls))
pred_test <- bind_rows(pred_test, pred_rf_umbral)

# Figura: sensibilidad, especificidad y J según el umbral (CV)
d_umbral <- perf_umbral |>
  mutate(metrica = factor(.metric, levels = c("sens", "spec", "j_index"),
                          labels = c("Sensibilidad (recall informales)",
                                     "Especificidad (recall formales)",
                                     "J de Youden")))
g_umbral <- ggplot(d_umbral, aes(.threshold, .estimate, colour = metrica)) +
  geom_vline(xintercept = 0.5, colour = tinta_2, linetype = "dashed", linewidth = 0.4) +
  geom_vline(xintercept = umbral_youden, colour = tinta, linewidth = 0.4) +
  geom_line(linewidth = 1) +
  annotate("label", x = 0.5, y = 0.08, label = "umbral 0,5", size = 3,
           colour = tinta_2, fill = "white", linewidth = 0) +
  annotate("label", x = umbral_youden, y = 0.08,
           label = paste0("Youden = ", format(umbral_youden, decimal.mark = ",")),
           size = 3, colour = tinta, fill = "white", linewidth = 0) +
  scale_colour_manual(values = c("#257de0", "#f47230", "#00b894")) +
  scale_x_continuous(labels = coma) + scale_y_continuous(labels = coma, limits = c(0, 1)) +
  labs(title = "Random Forest: métricas según el umbral de clasificación",
       subtitle = "Predicciones de validación cruzada (entrenamiento). Se clasifica como informal si P(informal) ≥ umbral",
       x = "Umbral sobre P(informal)", y = NULL,
       caption = "Fuente: INEI – ENAHO 2019–2023. El umbral se elige en la CV; el test no interviene.")
guardar(g_umbral, "test_umbral_rf.png")

# ---- 3. Métricas en el test e intervalos de confianza por bootstrap ----
etiquetas <- c(
  logistica     = "Regresión logística",
  arbol         = "Árbol de decisión",
  rf            = "Random Forest",
  rf_umbral     = "Random Forest + umbral Youden",
  rf_downsample = "Random Forest + submuestreo",
  c50           = "C5.0 boosting (AdaBoost)",
  xgb           = "XGBoost",
  voting        = "Voting suave (log + RF + XGB)",
  stacking      = "Stacking (lasso)"
)

metricas_test <- function(d) {
  tibble(
    roc_auc       = roc_auc_vec(d$informal, d$.pred_informal),
    pr_auc_formal = pr_auc_vec(d$informal, d$.pred_formal, event_level = "second"),
    bal_accuracy  = bal_accuracy_vec(d$informal, d$.pred_class),
    sens          = sens_vec(d$informal, d$.pred_class),
    spec          = spec_vec(d$informal, d$.pred_class),
    f_meas_formal = f_meas_vec(d$informal, d$.pred_class, event_level = "second"),
    accuracy      = accuracy_vec(d$informal, d$.pred_class)
  )
}

tabla_test <- pred_test |>
  group_by(modelo) |>
  group_modify(\(d, k) metricas_test(d)) |>
  ungroup()

# Bootstrap pareado: las MISMAS 500 remuestras del test para todos los modelos
set.seed(2026)
n_boot <- 500
indices <- replicate(n_boot, sample.int(nrow(test), replace = TRUE), simplify = FALSE)
filas_test <- sort(unique(pred_test$.row))

boot <- pred_test |>
  arrange(modelo, .row) |>
  group_by(modelo) |>
  group_modify(\(d, k) {
    map_dfr(indices, \(i) {
      b <- d[i, ]
      tibble(roc_auc = roc_auc_vec(b$informal, b$.pred_informal),
             bal_accuracy = bal_accuracy_vec(b$informal, b$.pred_class))
    })
  }) |>
  ungroup()

ic <- boot |>
  group_by(modelo) |>
  summarise(auc_li = quantile(roc_auc, 0.025), auc_ls = quantile(roc_auc, 0.975),
            bal_li = quantile(bal_accuracy, 0.025), bal_ls = quantile(bal_accuracy, 0.975))

tabla_test <- tabla_test |>
  left_join(ic, by = "modelo") |>
  mutate(modelo_etq = factor(etiquetas[modelo], levels = etiquetas)) |>
  arrange(modelo_etq) |>
  relocate(modelo_etq, .after = modelo)

write_csv(tabla_test, here("outputs", "tablas", "test_metricas.csv"))

cat("\n=== Métricas en el TEST (n =", nrow(test), ") ===\n")
cat("    sens = recall informales; spec = recall formales; IC 95 % bootstrap (500)\n\n")
tabla_test |>
  transmute(modelo = modelo_etq,
            roc_auc = sprintf("%.3f [%.3f–%.3f]", roc_auc, auc_li, auc_ls),
            pr_auc_formal = sprintf("%.3f", pr_auc_formal),
            bal_accuracy = sprintf("%.3f [%.3f–%.3f]", bal_accuracy, bal_li, bal_ls),
            sens = sprintf("%.3f", sens), spec = sprintf("%.3f", spec),
            f1_formal = sprintf("%.3f", f_meas_formal),
            accuracy = sprintf("%.3f", accuracy)) |>
  print(n = Inf, width = Inf)

# Comparación CV vs test (¿sobreajuste?)
cv_vs_test <- cv_todos |>
  filter(escenario == "completo", metrica %in% c("roc_auc", "bal_accuracy")) |>
  select(modelo, metrica, cv = media) |>
  pivot_wider(names_from = metrica, values_from = cv, names_prefix = "cv_") |>
  inner_join(select(tabla_test, modelo, modelo_etq, test_roc_auc = roc_auc,
                    test_bal_accuracy = bal_accuracy), by = "modelo") |>
  mutate(dif_roc_auc = test_roc_auc - cv_roc_auc,
         dif_bal_accuracy = test_bal_accuracy - cv_bal_accuracy) |>
  arrange(modelo_etq) |>
  select(modelo = modelo_etq, cv_roc_auc, test_roc_auc, dif_roc_auc,
         cv_bal_accuracy, test_bal_accuracy, dif_bal_accuracy)
write_csv(cv_vs_test, here("outputs", "tablas", "test_vs_cv.csv"))

cat("\n=== CV vs test (diferencia = test − CV) ===\n")
print(mutate(cv_vs_test, across(where(is.numeric), \(x) round(x, 3))), width = Inf)

# ---- 4. Curvas ROC y precisión-recall ----
modelos_curvas <- c("arbol", "logistica", "rf", "c50", "stacking")
colores_curvas <- c(arbol = "#f47230", logistica = "#257de0", rf = "#00b894",
                    c50 = "#f2a600", stacking = "#ee7fac")
etq_curvas <- etiquetas[modelos_curvas]
auc_etq <- tabla_test |> filter(modelo %in% modelos_curvas) |>
  mutate(etq = sprintf("%s (AUC %s)", etiquetas[modelo],
                       format(round(roc_auc, 3), decimal.mark = ","))) |>
  select(modelo, etq) |> tibble::deframe()

roc <- pred_test |>
  filter(modelo %in% modelos_curvas) |>
  group_by(modelo) |>
  roc_curve(informal, .pred_informal) |>
  ungroup()

g_roc <- ggplot(roc, aes(1 - specificity, sensitivity, colour = modelo)) +
  geom_abline(linetype = "dashed", colour = "#bbbbbb", linewidth = 0.4) +
  geom_path(linewidth = 0.9) +
  scale_colour_manual(values = colores_curvas, labels = auc_etq,
                      breaks = modelos_curvas) +
  coord_equal() +
  scale_x_continuous(labels = coma) + scale_y_continuous(labels = coma) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(title = "Curvas ROC en el conjunto de prueba",
       subtitle = "Clase evento: informal. Todos los ensambles superan al árbol individual",
       x = "1 − especificidad (formales clasificados como informales)",
       y = "Sensibilidad (informales detectados)", caption = fuente)
guardar(g_roc, "test_roc.png", ancho = 7.5, alto = 7)

# Precisión-recall de la clase FORMAL (la minoritaria)
prevalencia_formal <- mean(test$informal == "formal")
pr <- pred_test |>
  filter(modelo %in% modelos_curvas) |>
  group_by(modelo) |>
  pr_curve(informal, .pred_formal, event_level = "second") |>
  ungroup()
pr_etq <- tabla_test |> filter(modelo %in% modelos_curvas) |>
  mutate(etq = sprintf("%s (PR-AUC %s)", etiquetas[modelo],
                       format(round(pr_auc_formal, 3), decimal.mark = ","))) |>
  select(modelo, etq) |> tibble::deframe()

g_pr <- ggplot(pr, aes(recall, precision, colour = modelo)) +
  geom_hline(yintercept = prevalencia_formal, linetype = "dashed",
             colour = "#bbbbbb", linewidth = 0.4) +
  annotate("text", x = 0.02, y = prevalencia_formal + 0.03, hjust = 0, size = 3,
           colour = tinta_2,
           label = sprintf("Azar: %s %% formales", format(round(100 * prevalencia_formal, 1),
                                                         decimal.mark = ","))) +
  geom_path(linewidth = 0.9) +
  scale_colour_manual(values = colores_curvas, labels = pr_etq, breaks = modelos_curvas) +
  coord_equal() +
  scale_x_continuous(labels = coma) + scale_y_continuous(labels = coma, limits = c(0, 1)) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(title = "Precisión-recall de la clase formal (minoritaria)",
       subtitle = "Recall: % de formales detectados. Precisión: % de aciertos entre los predichos formales",
       x = "Recall (formales)", y = "Precisión (formales)", caption = fuente)
guardar(g_pr, "test_precision_recall.png", ancho = 7.5, alto = 7)

# ---- 5. Matrices de confusión ----
modelos_cm <- c("arbol", "rf", "rf_downsample", "stacking")
cm <- pred_test |>
  filter(modelo %in% modelos_cm) |>
  count(modelo, real = informal, predicho = .pred_class, .drop = FALSE) |>
  group_by(modelo, real) |>
  mutate(pct_real = n / sum(n)) |>
  ungroup() |>
  mutate(modelo = factor(etiquetas[modelo], levels = etiquetas[modelos_cm]),
         real = factor(real, levels = rev(niveles_cls)),
         etq = paste0(format(n, big.mark = " ", trim = TRUE), "\n(",
                      formatC(100 * pct_real, format = "f", digits = 1, decimal.mark = ","), " %)"),
         texto_claro = pct_real > 0.5)

g_cm <- ggplot(cm, aes(predicho, real, fill = pct_real)) +
  geom_tile(colour = "white", linewidth = 2) +
  geom_text(aes(label = etq, colour = texto_claro), size = 3.6, lineheight = 0.9) +
  scale_fill_gradientn(colours = c("#eef5fe", "#b9d8fa", "#6aa9ee", "#257de0", "#1757ac"),
                       limits = c(0, 1), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = tinta), guide = "none") +
  facet_wrap(~ modelo, nrow = 1) +
  labs(title = "Matrices de confusión en el conjunto de prueba (umbral 0,5)",
       subtitle = "Porcentaje sobre cada clase real: la diagonal es el recall de cada clase",
       x = "Clase predicha", y = "Clase real", caption = fuente) +
  theme(panel.grid = element_blank(), legend.position = "none")
guardar(g_cm, "test_matrices_confusion.png", ancho = 11, alto = 3.8)

# ---- 6. Interpretación: importancia por permutación (RF y stacking) ----
# DALEX con una función de predicción propia (P(formal)), que funciona con
# cualquier modelo: un workflow de tidymodels o el stack. La importancia de
# una variable es cuánto empeora el AUC (1 − AUC) al permutarla al azar en
# el test, rompiendo su relación con la clase.
modelo_rf <- extract_workflow(ajustes$rf)

prob_formal <- function(m, newdata) predict(m, newdata, type = "prob")$.pred_formal
x_test <- select(test, -informal)
y_test <- as.numeric(test$informal == "formal")

explicador <- list(
  rf       = DALEX::explain(modelo_rf, data = x_test, y = y_test,
                            predict_function = prob_formal,
                            label = "Random Forest", verbose = FALSE),
  stacking = DALEX::explain(stack_final, data = x_test, y = y_test,
                            predict_function = prob_formal,
                            label = "Stacking", verbose = FALSE)
)

etq_var <- c(
  sexo = "Sexo", edad = "Edad", estado_civil = "Estado civil",
  jefe_hogar = "Jefe de hogar", lengua_materna = "Lengua materna",
  nivel_educ = "Nivel educativo", area = "Área (urbana/rural)",
  categoria_ocup = "Categoría ocupacional (p507)", sector = "Sector (público/privado)",
  tamano_empresa = "Tamaño de empresa", rama = "Rama de actividad",
  horas_semana = "Horas trabajadas", tamano_hogar = "Tamaño del hogar"
)

set.seed(2026)
importancia <- imap_dfr(explicador, \(e, nombre) {
  mp <- model_parts(e, loss_function = loss_one_minus_auc, B = 10,
                    variables = predictoras, type = "raw")
  base <- mean(mp$dropout_loss[mp$variable == "_full_model_"])
  as_tibble(mp) |>
    filter(!variable %in% c("_full_model_", "_baseline_"), permutation > 0) |>
    group_by(variable) |>
    summarise(perdida_auc = mean(dropout_loss) - base,
              li = quantile(dropout_loss - base, 0.1),
              ls = quantile(dropout_loss - base, 0.9), .groups = "drop") |>
    mutate(modelo = nombre)
}) |>
  mutate(variable_etq = etq_var[variable])
write_csv(importancia, here("outputs", "tablas", "test_importancia_permutacion.csv"))

cat("\n=== Importancia por permutación (caída del AUC en el test) ===\n")
importancia |>
  select(modelo, variable, perdida_auc) |>
  pivot_wider(names_from = modelo, values_from = perdida_auc) |>
  arrange(desc(rf)) |>
  mutate(across(where(is.numeric), \(x) round(x, 4))) |>
  print(n = Inf)

top10 <- importancia |>
  group_by(modelo) |>
  slice_max(perdida_auc, n = 10) |>
  ungroup() |>
  mutate(modelo = factor(modelo, levels = c("rf", "stacking"),
                         labels = c("Random Forest", "Stacking")),
         variable_etq = reorder(paste(variable_etq, modelo, sep = "___"), perdida_auc))

g_imp <- ggplot(top10, aes(perdida_auc, variable_etq)) +
  geom_col(fill = "#257de0", width = 0.7) +
  geom_errorbar(aes(xmin = li, xmax = ls), orientation = "y", width = 0,
                colour = tinta_2, linewidth = 0.4) +
  facet_wrap(~ modelo, scales = "free_y") +
  scale_y_discrete(labels = \(x) sub("___.*$", "", x)) +
  scale_x_continuous(labels = scales::label_number(accuracy = 0.001, decimal.mark = ",")) +
  labs(title = "¿Qué variables usa el modelo? Importancia por permutación",
       subtitle = "Caída del AUC en el test al permutar cada variable (media de 10 permutaciones; barras: percentiles 10–90)",
       x = "Pérdida de AUC", y = NULL, caption = fuente) +
  theme(panel.grid.major.y = element_blank())
guardar(g_imp, "test_importancia_permutacion.png", ancho = 10, alto = 5)

# ---- 7. Interpretación: dependencia parcial (PDP) ----
# Para cada valor de la variable, se fija ese valor en TODOS los trabajadores
# (de una muestra del test) y se promedia la probabilidad predicha de ser
# FORMAL. Describe cómo se asocia cada valor de la variable con la predicción
# del modelo, con el resto de características fijas.
# OJO: la dependencia parcial NO implica causalidad. Muestra lo que aprendió
# el modelo de datos observacionales (asociaciones), no el efecto que tendría
# cambiar esa característica a un trabajador; además, las variables están
# correlacionadas entre sí (p. ej. tamaño de empresa, rama y educación).
vars_pdp <- importancia |>
  filter(modelo == "rf") |>
  slice_max(perdida_auc, n = 3) |>
  pull(variable)
cat("\nVariables para la dependencia parcial (top 3 del RF):",
    paste(vars_pdp, collapse = ", "), "\n")

set.seed(2026)
muestra_pdp <- slice_sample(test, n = 800)

# Grilla: todos los niveles (factores, en su orden lógico) o percentiles 5–95
grilla_var <- function(v) {
  x <- train[[v]]
  if (is.factor(x)) levels(x)
  else unique(round(quantile(x, probs = seq(0.05, 0.95, by = 0.05), na.rm = TRUE)))
}

# Etiquetas legibles para las categorías del gráfico
etq_niveles <- c(
  agropecuario_pesca = "Agropecuario y pesca", mineria = "Minería",
  manufactura = "Manufactura", construccion = "Construcción", comercio = "Comercio",
  transporte_comunicaciones = "Transporte y comunic.", servicios = "Servicios",
  hasta_20 = "Hasta 20", `21_a_100` = "21 a 100", mas_de_100 = "Más de 100",
  sin_nivel_inicial = "Sin nivel / inicial", primaria = "Primaria",
  secundaria = "Secundaria", sup_no_univ = "Superior no univ.", sup_univ = "Superior univ."
)

pdp <- map_dfr(vars_pdp, \(v) {
  grilla <- grilla_var(v)
  map_dfr(seq_along(grilla), \(k) {
    d <- muestra_pdp
    d[[v]] <- if (is.factor(d[[v]])) factor(grilla[k], levels = levels(d[[v]])) else grilla[k]
    tibble(variable = v, valor = as.character(grilla[k]),
           orden = if (is.factor(train[[v]])) k else as.numeric(grilla[k]),
           rf = mean(prob_formal(modelo_rf, d)),
           stacking = mean(prob_formal(stack_final, d)))
  })
}) |>
  pivot_longer(c(rf, stacking), names_to = "modelo", values_to = "p_formal") |>
  mutate(modelo = factor(modelo, levels = c("rf", "stacking"),
                         labels = c("Random Forest", "Stacking")),
         valor_etq = coalesce(unname(etq_niveles[valor]), valor))
write_csv(pdp, here("outputs", "tablas", "test_dependencia_parcial.csv"))

graf_pdp <- function(v) {
  d <- filter(pdp, variable == v)
  numerica <- !is.factor(train[[v]])
  g <- ggplot(d, aes(x = if (numerica) as.numeric(valor) else reorder(valor_etq, orden),
                     y = p_formal, colour = modelo, group = modelo))
  g <- if (numerica) g + geom_line(linewidth = 1) else
    g + geom_line(linewidth = 0.5, alpha = 0.5) + geom_point(size = 2.4)
  g + scale_colour_manual(values = c("Random Forest" = "#257de0", "Stacking" = "#f47230")) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 1, decimal.mark = ","),
                       limits = c(0, NA)) +
    labs(title = etq_var[v], x = NULL, y = "P(formal) promedio") +
    theme(axis.text.x = element_text(angle = if (numerica) 0 else 30,
                                     hjust = if (numerica) 0.5 else 1),
          plot.margin = margin(5, 10, 5, 30))
}

g_pdp <- wrap_plots(map(vars_pdp, graf_pdp), nrow = 1, guides = "collect") +
  plot_annotation(
    title = "Dependencia parcial: probabilidad predicha de ser formal según cada variable",
    subtitle = "Promedio sobre 800 trabajadores del test, fijando cada valor de la variable y manteniendo el resto",
    caption = paste(fuente, "Muestra asociaciones aprendidas por el modelo, no efectos causales."),
    theme = theme(plot.title = element_text(face = "bold", size = 13))) &
  theme(legend.position = "top")
guardar(g_pdp, "test_dependencia_parcial.png", ancho = 12, alto = 5)

# ---- 8. Modelo final ----
# Elección con la CV, no con el test (elegir mirando el test lo contaminaría):
#   - En CV, voting y stacking (AUC 0,976) superan a RF (0,975) por menos de
#     un error estándar. Por la regla de un error estándar se prefiere el
#     modelo más simple: Random Forest.
#   - Para detectar formales se usa el umbral de Youden elegido en la CV,
#     que en vez de submuestrear reutiliza el mismo modelo.
modelo_final <- list(
  descripcion = "Random Forest (ranger, 500 árboles), escenario completo, umbral de Youden",
  workflow    = butcher::butcher(modelo_rf),
  umbral      = umbral_youden,
  regla       = "informal si P(informal) >= umbral; formal en otro caso",
  hiperparametros = select_best(res_rf, metric = "roc_auc"),
  niveles     = niveles_cls,
  metricas_test = filter(tabla_test, modelo == "rf_umbral")
)
saveRDS(modelo_final, here("outputs", "modelos", "modelo_final.rds"), compress = "xz")

saveRDS(list(pred_test = pred_test, tabla_test = tabla_test, boot = boot,
             perf_umbral = perf_umbral, umbral_youden = umbral_youden,
             importancia = importancia, pdp = pdp, cv_vs_test = cv_vs_test),
        here("outputs", "modelos", "res_evaluacion.rds"), compress = "xz")

# ---- 9. Conclusiones (para el video y el README) ----
# Las cifras se calculan con los resultados de arriba. La conclusión 5 usa
# lenguaje de asociación: la dependencia parcial describe predicciones del
# modelo, no efectos causales.
pct <- function(x, dig = 0) paste0(formatC(100 * x, format = "f", digits = dig,
                                           decimal.mark = ","), " %")
dec <- function(x) formatC(x, format = "f", digits = 3, decimal.mark = ",")
m   <- \(mod, met) tabla_test[[met]][tabla_test$modelo == mod]
p_rf <- \(v, val) pdp$p_formal[pdp$variable == v & pdp$valor == val &
                                 pdp$modelo == "Random Forest"]
ens <- c("rf", "c50", "xgb", "voting", "stacking")

# Modelos clasificados con el umbral 0,5 (sin ajuste de umbral ni submuestreo)
umbral_05 <- !tabla_test$modelo %in% c("rf_umbral", "rf_downsample")
cat("\n=== Conclusiones ===\n")
cat(sprintf(paste0(
  "1. La exactitud engaña: con umbral 0,5 todos los modelos superan el %s de exactitud,\n",
  "   pero ninguno detecta más del %s de los formales. Decir \"todos son\n",
  "   informales\" ya acertaría en el %s de los casos.\n"),
  pct(min(tabla_test$accuracy[umbral_05])), pct(max(tabla_test$spec[umbral_05])),
  pct(mean(test$informal == "informal"))))
cat(sprintf(paste0(
  "2. Los ensambles superan al árbol individual (AUC %s frente a %s–%s), aunque\n",
  "   entre ellos las diferencias son mínimas y sus IC 95 %% se superponen.\n"),
  dec(m("arbol", "roc_auc")), dec(min(tabla_test$roc_auc[tabla_test$modelo %in% ens])),
  dec(max(tabla_test$roc_auc[tabla_test$modelo %in% ens]))))
cat(sprintf(paste0(
  "3. Ajustar el umbral ≈ submuestrear: con el umbral de Youden (%s, elegido en la CV)\n",
  "   el RF detecta el %s de los formales (exactitud balanceada %s), igual que el RF\n",
  "   con submuestreo (%s; %s), sin reentrenar el modelo.\n"),
  format(umbral_youden, decimal.mark = ","), pct(m("rf_umbral", "spec")),
  dec(m("rf_umbral", "bal_accuracy")), pct(m("rf_downsample", "spec")),
  dec(m("rf_downsample", "bal_accuracy"))))
top3 <- importancia |> filter(modelo == "rf") |> slice_max(perdida_auc, n = 3) |>
  pull(variable_etq)
cat(sprintf(paste0(
  "4. Las variables con más peso en las predicciones son: %s.\n",
  "   Sexo, lengua materna y tamaño del hogar aportan poco una vez conocidas esas.\n"),
  paste(tolower(top3), collapse = ", ")))
cat(sprintf(paste0(
  "5. Según el modelo (asociación, no causalidad): los trabajadores de empresas de más\n",
  "   de 100 personas tienen una probabilidad predicha de ser formales de ~%s, frente\n",
  "   a ~%s en empresas de hasta 20; con educación superior universitaria, ~%s frente\n",
  "   a ~%s sin nivel o con inicial; en agropecuario y pesca, ~%s. La dependencia\n",
  "   parcial no implica causalidad: describe asociaciones en datos observacionales,\n",
  "   y estas variables están correlacionadas entre sí.\n"),
  pct(p_rf("tamano_empresa", "mas_de_100")), pct(p_rf("tamano_empresa", "hasta_20")),
  pct(p_rf("nivel_educ", "sup_univ")), pct(p_rf("nivel_educ", "sin_nivel_inicial")),
  pct(p_rf("rama", "agropecuario_pesca"))))

message("\n✔ Guardado: outputs/modelos/modelo_final.rds y res_evaluacion.rds")
message("✔ Guardado: outputs/tablas/test_*.csv")
message("✔ Guardado: outputs/figuras/test_*.png")
