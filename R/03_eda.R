# =============================================================================
# 03_eda.R
# Proyecto : Modelos de ensamble para predecir la informalidad laboral en Puno
# Etapa    : 4. Análisis exploratorio (EDA)
# Qué hace : 1. Balance de la clase (muestra y expandido con fac500a)
#            2. % de informalidad ponderado por cada predictora categórica
#            3. Evolución 2019–2023 (¿2020 se comporta distinto?)
#            4. Distribución de edad, horas_semana y tamano_hogar según informal
#            5. Asociación entre predictoras: V de Cramér y correlaciones
# Lee      : data/processed/puno_ocupados.csv
# Guarda   : outputs/figuras/eda_*.png (300 dpi)
#            outputs/tablas/eda_*.csv
# Nota     : fac500a solo se usa para los porcentajes descriptivos.
# =============================================================================

library(here)
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(ggplot2)
library(scales)

set.seed(2026)

dir.create(here("outputs", "figuras"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tablas"), recursive = TRUE, showWarnings = FALSE)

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

# Nombres legibles para títulos y ejes
etiqueta_var <- c(
  nivel_educ = "Nivel educativo", area = "Área", sexo = "Sexo",
  lengua_materna = "Lengua materna", rama = "Rama de actividad",
  categoria_ocup = "Categoría ocupacional", sector = "Sector",
  tamano_empresa = "Tamaño de la empresa", anio = "Año",
  estado_civil = "Estado civil", jefe_hogar = "Jefe(a) de hogar",
  edad = "Edad (años)", horas_semana = "Horas trabajadas por semana",
  tamano_hogar = "Miembros del hogar", informal = "Informal (objetivo)"
)
etiqueta_cat <- c(
  sin_nivel_inicial = "Sin nivel / inicial", primaria = "Primaria",
  secundaria = "Secundaria", sup_no_univ = "Superior no univ.",
  sup_univ = "Superior univ.", urbana = "Urbana", rural = "Rural",
  hombre = "Hombre", mujer = "Mujer", castellano = "Castellano",
  quechua = "Quechua", aimara = "Aimara", otra = "Otra",
  agropecuario_pesca = "Agropecuario y pesca", mineria = "Minería",
  manufactura = "Manufactura", construccion = "Construcción",
  comercio = "Comercio", transporte_comunicaciones = "Transporte y comunic.",
  servicios = "Servicios", empleador = "Empleador", independiente = "Independiente",
  empleado = "Empleado", obrero = "Obrero",
  familiar_no_remunerado = "Familiar no remunerado", otro = "Otro (hogar/otro)",
  privado = "Privado", publico = "Público", no_asalariado = "No asalariado",
  hasta_20 = "Hasta 20", `21_a_100` = "21 a 100", mas_de_100 = "Más de 100",
  informal = "Informal", formal = "Formal"
)
rotular <- function(x) ifelse(x %in% names(etiqueta_cat), etiqueta_cat[x], x)

# -----------------------------------------------------------------------------
# Estilo común (theme_minimal, tintas neutras, colores validados por CVD)
# -----------------------------------------------------------------------------
col_informal <- "#f47230"   # naranja
col_formal   <- "#257de0"   # azul
tinta        <- "#191919"
tinta_2      <- "#666666"
colores_clase <- c(informal = col_informal, formal = col_formal)

tema <- theme_minimal(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", colour = tinta, size = 13),
    plot.subtitle      = element_text(colour = tinta_2, margin = margin(b = 8)),
    plot.caption       = element_text(colour = tinta_2, size = 8, hjust = 0),
    axis.text          = element_text(colour = tinta_2),
    axis.title         = element_text(colour = tinta_2),
    strip.text         = element_text(face = "bold", colour = tinta, hjust = 0),
    panel.grid.major   = element_line(colour = "#e7e7e7", linewidth = 0.3),
    panel.grid.minor   = element_blank(),
    legend.position    = "top",
    legend.justification = "left",
    legend.title       = element_blank(),
    plot.title.position = "plot",
    plot.caption.position = "plot"
  )
theme_set(tema)

fuente <- "Fuente: INEI – ENAHO 2019–2023. Ocupados residentes de Puno."

guardar <- function(grafico, nombre, ancho = 8, alto = 5) {
  ggsave(here("outputs", "figuras", nombre), grafico, width = ancho,
         height = alto, dpi = 300, bg = "white", device = ragg::agg_png)
}

pct_ponderado <- function(datos) {
  datos |>
    summarise(
      n = n(),
      n_informal = sum(informal == "informal"),
      pct_informal_muestra = 100 * mean(informal == "informal"),
      pct_informal = 100 * sum(fac500a * (informal == "informal")) / sum(fac500a),
      .groups = "drop"
    )
}

promedio_puno <- pct_ponderado(puno)$pct_informal

# -----------------------------------------------------------------------------
# 1. Balance de la clase
# -----------------------------------------------------------------------------
balance <- bind_rows(
  puno |> count(informal) |> mutate(medida = "Muestra (casos)", valor = n),
  puno |> group_by(informal) |> summarise(valor = sum(fac500a)) |>
    mutate(medida = "Expandido (fac500a)")
) |>
  group_by(medida) |>
  mutate(pct = 100 * valor / sum(valor)) |>
  ungroup() |>
  mutate(medida = factor(medida, levels = c("Muestra (casos)", "Expandido (fac500a)")))

write_csv(balance, here("outputs", "tablas", "eda_balance_clase.csv"))

g1 <- ggplot(balance, aes(x = pct, y = medida, fill = informal)) +
  geom_col(width = 0.55, colour = "white", linewidth = 0.6,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = paste0(rotular(as.character(informal)), "\n",
                               number(pct, accuracy = 0.1, decimal.mark = ","), " %")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            colour = "white", fontface = "bold", size = 3.6, lineheight = 0.9) +
  scale_fill_manual(values = colores_clase, labels = rotular) +
  scale_x_continuous(labels = label_percent(scale = 1), expand = c(0, 0)) +
  labs(title = "9 de cada 10 ocupados de Puno tienen empleo informal",
       subtitle = paste0("Clases muy desbalanceadas: un modelo que diga \"todos son informales\" ",
                         "acierta ~90 %.\nPor eso la exactitud engaña y se comparan AUC, F1 y balanced accuracy."),
       x = NULL, y = NULL, caption = fuente) +
  theme(legend.position = "none", panel.grid.major.y = element_blank())
guardar(g1, "eda_01_balance_clase.png", alto = 3.6)

# -----------------------------------------------------------------------------
# 2. % de informalidad ponderado por predictora
# -----------------------------------------------------------------------------
vars_cruce <- c("nivel_educ", "area", "sexo", "lengua_materna", "rama",
                "categoria_ocup", "sector", "tamano_empresa", "anio")

cruces <- map_dfr(vars_cruce, \(v) {
  puno |>
    filter(!is.na(.data[[v]])) |>
    group_by(categoria = as.character(.data[[v]])) |>
    pct_ponderado() |>
    mutate(variable = v, .before = 1)
})

walk(vars_cruce, \(v) write_csv(filter(cruces, variable == v),
                                here("outputs", "tablas", paste0("eda_cruce_", v, ".csv"))))

graficar_cruce <- function(v) {
  d <- filter(cruces, variable == v) |>
    mutate(etiqueta = rotular(categoria))
  # Barras de mayor a menor (el año se deja en orden cronológico)
  d$etiqueta <- if (v == "anio") factor(d$etiqueta, levels = rev(sort(d$etiqueta))) else
    reorder(d$etiqueta, d$pct_informal)
  ggplot(d, aes(x = pct_informal, y = etiqueta)) +
    geom_col(fill = col_informal, width = 0.65) +
    geom_vline(xintercept = promedio_puno, linetype = "dashed",
               colour = tinta_2, linewidth = 0.5) +
    # Etiqueta con fondo blanco para que no la cruce la línea del promedio
    geom_label(aes(label = paste0(number(pct_informal, accuracy = 0.1, decimal.mark = ","),
                                  " %  (n = ", number(n, big.mark = " "), ")")),
               hjust = -0.05, size = 3, colour = tinta, fill = "white",
               label.size = 0, label.padding = unit(0.12, "lines")) +
    scale_x_continuous(labels = label_percent(scale = 1), limits = c(0, 128),
                       breaks = seq(0, 100, 25), expand = c(0, 0)) +
    labs(title = paste0("% de empleo informal según ", tolower(etiqueta_var[[v]])),
         subtitle = paste0("Ponderado con el factor de expansión. Línea punteada: promedio de Puno (",
                           number(promedio_puno, accuracy = 0.1, decimal.mark = ","), " %)."),
         x = "% informal", y = NULL, caption = fuente) +
    theme(panel.grid.major.y = element_blank())
}

walk2(vars_cruce, seq_along(vars_cruce), \(v, i) {
  n_cat <- n_distinct(filter(cruces, variable == v)$categoria)
  guardar(graficar_cruce(v), sprintf("eda_02_%02d_informal_por_%s.png", i, v),
          alto = 1.6 + 0.42 * n_cat)
})

# Panel resumen (todas las variables, para una diapositiva)
panel <- cruces |>
  filter(variable != "anio") |>
  mutate(variable = factor(etiqueta_var[variable], levels = etiqueta_var[vars_cruce]),
         etiqueta = paste0(rotular(categoria), "___", variable)) |>
  mutate(etiqueta = reorder(etiqueta, pct_informal))

g2 <- ggplot(panel, aes(x = pct_informal, y = etiqueta)) +
  geom_col(fill = col_informal, width = 0.65) +
  geom_vline(xintercept = promedio_puno, linetype = "dashed", colour = tinta_2) +
  geom_label(aes(label = number(pct_informal, accuracy = 1)), hjust = -0.1,
             size = 2.6, colour = tinta, fill = "white", label.size = 0,
             label.padding = unit(0.1, "lines")) +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  scale_y_discrete(labels = \(x) sub("___.*$", "", x)) +
  scale_x_continuous(labels = label_percent(scale = 1), limits = c(0, 112),
                     breaks = seq(0, 100, 25), expand = c(0, 0)) +
  labs(title = "¿Quiénes son más informales en Puno?",
       subtitle = "% de empleo informal ponderado. Línea punteada: promedio de Puno.",
       x = "% informal", y = NULL, caption = fuente) +
  theme(panel.grid.major.y = element_blank())
guardar(g2, "eda_02_00_panel_informal_por_variable.png", ancho = 10, alto = 11)

# -----------------------------------------------------------------------------
# 3. Evolución 2019–2023: ¿2020 es distinto?
# -----------------------------------------------------------------------------
evolucion <- puno |> group_by(anio) |> pct_ponderado()

# Composición del empleo por año: si 2020 cambia la mezcla de trabajadores,
# el % informal puede moverse aunque cada grupo se comporte igual
composicion <- puno |>
  select(anio, fac500a, categoria_ocup, area, rama, sector) |>
  pivot_longer(-c(anio, fac500a), names_to = "variable", values_to = "categoria") |>
  group_by(anio, variable, categoria) |>
  summarise(peso = sum(fac500a), .groups = "drop_last") |>
  mutate(pct = round(100 * peso / sum(peso), 1)) |>
  ungroup() |>
  select(-peso) |>
  pivot_wider(names_from = anio, values_from = pct, names_prefix = "a")

write_csv(evolucion, here("outputs", "tablas", "eda_evolucion_anio.csv"))
write_csv(composicion, here("outputs", "tablas", "eda_composicion_anio.csv"))

evol_largo <- evolucion |>
  select(anio, `Ponderado (fac500a)` = pct_informal,
         `Muestra` = pct_informal_muestra) |>
  pivot_longer(-anio, names_to = "medida", values_to = "pct")

g3 <- ggplot(evol_largo, aes(x = anio, y = pct, colour = medida)) +
  annotate("rect", xmin = 2019.6, xmax = 2020.4, ymin = -Inf, ymax = Inf,
           fill = "#efefef") +
  annotate("text", x = 2020, y = 94.6, label = "Pandemia", colour = tinta_2, size = 3) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.4) +
  geom_text(data = filter(evol_largo, anio == 2023),
            aes(label = medida), hjust = -0.18, size = 3.2, colour = tinta,
            show.legend = FALSE) +
  geom_text(aes(label = number(pct, accuracy = 0.1, decimal.mark = ",")),
            vjust = -1, size = 2.8, colour = tinta_2, show.legend = FALSE) +
  scale_colour_manual(values = c(`Ponderado (fac500a)` = col_informal, Muestra = "#999999")) +
  scale_x_continuous(breaks = 2019:2023, limits = c(2018.8, 2024.2)) +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(84, 95)) +
  labs(title = "La informalidad en Puno se mantiene entre 87 % y 91 %",
       subtitle = "% de empleo informal por año. El eje no empieza en cero para ver la variación.",
       x = NULL, y = "% informal", caption = fuente) +
  theme(legend.position = "none", panel.grid.major.x = element_blank())
guardar(g3, "eda_03_evolucion_anual.png", alto = 4.2)

# -----------------------------------------------------------------------------
# 4. Variables numéricas según informal
# -----------------------------------------------------------------------------
numericas <- c("edad", "horas_semana", "tamano_hogar")

resumen_num <- puno |>
  select(informal, all_of(numericas)) |>
  pivot_longer(-informal, names_to = "variable", values_to = "valor") |>
  group_by(variable, informal) |>
  summarise(n = sum(!is.na(valor)), media = mean(valor, na.rm = TRUE),
            mediana = median(valor, na.rm = TRUE),
            p25 = quantile(valor, 0.25, na.rm = TRUE),
            p75 = quantile(valor, 0.75, na.rm = TRUE), .groups = "drop")
write_csv(resumen_num, here("outputs", "tablas", "eda_numericas_por_clase.csv"))

g4 <- puno |>
  select(informal, all_of(numericas)) |>
  pivot_longer(-informal, names_to = "variable", values_to = "valor") |>
  mutate(variable = factor(etiqueta_var[variable], levels = etiqueta_var[numericas])) |>
  ggplot(aes(x = informal, y = valor, fill = informal)) +
  geom_boxplot(width = 0.55, outlier.size = 0.4, outlier.alpha = 0.25,
               colour = tinta_2, linewidth = 0.35) +
  facet_wrap(~ variable, scales = "free_y") +
  scale_fill_manual(values = colores_clase, labels = rotular) +
  scale_x_discrete(labels = rotular) +
  labs(title = "Edad, horas y tamaño del hogar según condición de empleo",
       subtitle = "Caja: percentiles 25–75; línea: mediana.",
       x = NULL, y = NULL, caption = fuente) +
  theme(legend.position = "none", panel.grid.major.x = element_blank())
guardar(g4, "eda_04_numericas_por_clase.png", ancho = 9, alto = 4.5)

# -----------------------------------------------------------------------------
# 5. Asociación entre predictoras
# -----------------------------------------------------------------------------
# V de Cramér (sin ponderar): 0 = independencia, 1 = asociación perfecta
v_cramer <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  tab <- table(x[ok], y[ok])
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (min(dim(tab)) < 2) return(NA_real_)
  chi2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  as.numeric(sqrt(chi2 / (sum(tab) * (min(dim(tab)) - 1))))
}

categoricas <- c("informal", "categoria_ocup", "sector", "tamano_empresa", "rama",
                 "nivel_educ", "area", "lengua_materna", "sexo", "estado_civil",
                 "jefe_hogar", "anio")

matriz_v <- expand_grid(var1 = categoricas, var2 = categoricas) |>
  mutate(v = map2_dbl(var1, var2, \(a, b) if (a == b) 1 else
    v_cramer(puno[[a]], puno[[b]])))
write_csv(matriz_v, here("outputs", "tablas", "eda_v_cramer.csv"))

orden <- etiqueta_var[categoricas]
g5 <- matriz_v |>
  mutate(var1 = factor(etiqueta_var[var1], levels = orden),
         var2 = factor(etiqueta_var[var2], levels = rev(orden))) |>
  ggplot(aes(x = var1, y = var2, fill = v)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = number(v, accuracy = 0.01, decimal.mark = ","),
                colour = v > 0.5), size = 2.7, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = tinta)) +
  scale_fill_gradientn(colours = c("#f5f9fe", "#9dc8f7", "#338ced", "#1757ac", "#0e3d7e"),
                       limits = c(0, 1), name = "V de Cramér",
                       labels = label_number(accuracy = 0.25, decimal.mark = ",")) +
  labs(title = "Asociación entre variables categóricas (V de Cramér)",
       subtitle = "Valores altos entre predictoras indican redundancia; la primera fila/columna es la asociación con el objetivo.",
       x = NULL, y = NULL, caption = fuente) +
  theme(axis.text.x = element_text(angle = 40, hjust = 1),
        panel.grid = element_blank(), legend.position = "right",
        legend.title = element_text(colour = tinta_2, size = 9))
guardar(g5, "eda_05_v_cramer.png", ancho = 9, alto = 7.5)

# Correlación (Spearman) entre numéricas
correlaciones <- cor(puno[, c(numericas, "jefe_hogar")], method = "spearman",
                     use = "pairwise.complete.obs")
corr_tabla <- as_tibble(correlaciones, rownames = "variable")
write_csv(corr_tabla, here("outputs", "tablas", "eda_correlacion_numericas.csv"))

# Asociación de cada predictora con el objetivo (las numéricas se discretizan
# en quintiles para poder usar la misma medida)
asociacion_objetivo <- map_dfr(
  setdiff(c(categoricas, numericas), "informal"), \(v) {
    x <- puno[[v]]
    if (v %in% numericas) x <- cut(x, unique(quantile(x, 0:5 / 5, na.rm = TRUE)),
                                   include.lowest = TRUE)
    tibble(variable = v, v_cramer = v_cramer(x, puno$informal))
  }) |>
  arrange(desc(v_cramer))
write_csv(asociacion_objetivo, here("outputs", "tablas", "eda_asociacion_objetivo.csv"))

g6 <- asociacion_objetivo |>
  mutate(variable = reorder(etiqueta_var[variable], v_cramer)) |>
  ggplot(aes(x = v_cramer, y = variable)) +
  geom_col(fill = col_formal, width = 0.65) +
  geom_text(aes(label = number(v_cramer, accuracy = 0.01, decimal.mark = ",")),
            hjust = -0.15, size = 3, colour = tinta) +
  scale_x_continuous(limits = c(0, max(asociacion_objetivo$v_cramer) * 1.15),
                     labels = label_number(accuracy = 0.1, decimal.mark = ","),
                     expand = c(0, 0)) +
  labs(title = "¿Qué variables se asocian más con la informalidad?",
       subtitle = "V de Cramér con el objetivo (numéricas agrupadas en quintiles). Sin variables de fuga.",
       x = "V de Cramér", y = NULL, caption = fuente) +
  theme(panel.grid.major.y = element_blank())
guardar(g6, "eda_06_asociacion_con_objetivo.png", alto = 5)

# -----------------------------------------------------------------------------
# Resumen en consola
# -----------------------------------------------------------------------------
cat("\n=== Balance ===\n"); print(balance)
cat("\n=== % informal ponderado por variable (mayor a menor) ===\n")
cruces |> arrange(variable, desc(pct_informal)) |>
  mutate(across(starts_with("pct"), \(x) round(x, 1))) |> print(n = Inf)
cat("\n=== Composición por año (% ponderado) ===\n"); print(composicion, n = Inf)
cat("\n=== Numéricas por clase ===\n"); print(resumen_num)
cat("\n=== Asociación con el objetivo ===\n"); print(asociacion_objetivo)
cat("\n=== Pares de predictoras con V de Cramér > 0,4 ===\n")
matriz_v |> filter(var1 < var2, var1 != "informal", var2 != "informal", v > 0.4) |>
  arrange(desc(v)) |> print()
cat("\n=== Correlación de Spearman entre numéricas ===\n"); print(round(correlaciones, 2))

message("\n✔ Figuras en outputs/figuras/ y tablas en outputs/tablas/")
