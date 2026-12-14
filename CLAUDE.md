# Contexto del proyecto: Modelos de ensamble para predecir la informalidad laboral en Puno

> Este archivo describe el proyecto completo para trabajar con Claude Code.
> Colócalo en la raíz del repositorio con el nombre `CLAUDE.md` (Claude Code lo lee automáticamente).

---

## 1. El encargo (requisitos del docente)

- **Tema asignado:** Modelos de ensamble.
- **Video:** 15 a 20 minutos, publicado en YouTube con visibilidad **pública**, con **cámara encendida durante toda la exposición**. Hay que explicar los conceptos con las diapositivas del curso, sin limitarse a leerlas.
- **Ejemplo original** en **R**, desarrollado en **Positron**, aplicado a una problemática de **Puno**, con **datos reales** (ENAHO). Debe incluir aplicación del método, comparación e interpretación de resultados.
- **Repositorio público en GitHub** con código, datos e instrucciones de reproducción, y **mínimo 8 commits**, uno por etapa del proceso de data science.
- **Entrega final:** PDF de una página con datos personales, tema asignado, enlace al video y enlace al repositorio. Se sube al aula virtual y se publica en el foro.

---

## 2. Problemática

El Perú tiene un mercado laboral muy informal: alrededor de 7 de cada 10 trabajadores tienen empleo informal (ComexPerú reporta 70,2 % para 2025, por encima del promedio de América Latina y el Caribe). **Puno está entre los casos más graves del país:**

- Según el IPE, Puno tiene una informalidad de alrededor del **88 %**, la segunda más alta del país después de Cajamarca (89 %). Lima está en 55 %.
- En 2025, **Juliaca** fue la ciudad con mayor tasa de empleo informal entre las ciudades que mide el INEI (**82,3 %**).
- En el Índice de Competitividad Laboral 2025 de ComexPerú, Puno quedó otra vez **en el último lugar** (26,1 puntos).

Un empleo informal significa trabajar sin seguro de salud pagado por el empleador, sin pensión y sin protección laboral. Identificar qué perfiles de trabajador tienen más probabilidad de ser informales sirve para focalizar políticas de formalización.

### Definición operativa (INEI / MTPE)

Tienen **empleo informal**:
- los patronos e independientes cuya unidad productiva **no está registrada en la SUNAT**;
- los asalariados **sin seguridad social financiada por su empleador**;
- los **trabajadores familiares no remunerados**.

En la ENAHO esta clasificación ya viene calculada en el **módulo 500**, en la variable **`ocupinf`** (1 = empleo informal, 2 = empleo formal).

---

## 3. Pregunta y objetivos

**Pregunta de investigación:**
¿Qué tan bien predicen los modelos de ensamble la condición de informalidad laboral de los trabajadores de Puno en comparación con un modelo individual, y qué factores la explican mejor?

**Objetivo general:**
Comparar modelos de ensamble (Bagging, Random Forest, Boosting y Stacking) contra un árbol de decisión individual para clasificar el empleo informal en Puno con datos de la ENAHO.

**Objetivos específicos:**
1. Construir una base de trabajadores ocupados de Puno a partir de los módulos 200, 300 y 500 de la ENAHO.
2. Entrenar y validar los modelos con validación cruzada.
3. Comparar su desempeño con métricas adecuadas para clases desbalanceadas.
4. Interpretar la importancia de las variables y sus implicancias para política pública.

---

## 4. Por qué modelos de ensamble

- La informalidad depende de muchos factores que interactúan de forma no lineal (educación × área rural, edad × rama de actividad, etc.). Un solo árbol captura esas interacciones, pero se sobreajusta.
- **Bagging y Random Forest** reducen la **varianza**: promedian muchos árboles entrenados con muestras bootstrap; Random Forest además sortea las variables en cada división.
- **Boosting** (AdaBoost, Gradient Boosting, XGBoost) reduce el **sesgo**: entrena árboles en secuencia y cada uno corrige los errores del anterior.
- **Voting y Stacking** combinan modelos de distinta naturaleza. En el stacking, un metamodelo aprende a ponderar sus predicciones.
- **Lección clave para el video:** en Puno las clases están muy desbalanceadas (~88 % informal). Un modelo que diga "todos son informales" ya tiene ~88 % de exactitud, así que **la exactitud engaña**. Hay que comparar con **AUC-ROC, F1, balanced accuracy y sensibilidad o especificidad para la clase formal**.

---

## 5. Datos

**Fuente:** INEI – Encuesta Nacional de Hogares (ENAHO), Condiciones de Vida y Pobreza, metodología actualizada, periodo anual.
Portal: https://proyectos.inei.gob.pe/microdatos/

**Nota:** los módulos se reutilizan del trabajo de regresión bietápica, pero la limpieza se rehace en este repositorio. No usar la `base_modelo` de ese trabajo.

### Estructura real de `data/raw/` (revisada con `R/01b_revision_datos.R`)

Los archivos están en **CSV** (no .dta), tal como salen del zip del INEI:

```
data/raw/<año>/<código>-Modulo<NN>/Enaho01[a|A]-<año>-<módulo>.csv
data/raw/<año>/<código>-Modulo<NN>/Diccionario*.pdf   (+ fichas, tablas CIIU/CNO)
```

| Año | Código INEI | Módulo 200 | Módulo 300 | Módulo 500 |
|---|---|---|---|---|
| 2018 | 634 | `Enaho01-2018-200.csv` | `Enaho01a-2018-300.csv` | `Enaho01a-2018-500.csv` |
| 2019 | 687 | `Enaho01-2019-200.csv` | `Enaho01A-2019-300.csv` | `Enaho01a-2019-500.csv` |
| 2020 | 737 | `Enaho01-2020-200.csv` | `Enaho01A-2020-300.csv` | `Enaho01A-2020-500.csv` |
| 2021 | 759 | `Enaho01-2021-200.csv` | `Enaho01a-2021-300.csv` | `Enaho01a-2021-500.csv` |
| 2022 | 784 | `Enaho01-2022-200.csv` | `Enaho01a-2022-300.csv` | `Enaho01a-2022-500.csv` |
| 2023 | 906 | `Enaho01-2023-200.csv` | `Enaho01A-2023-300.csv` | `Enaho01a-2023-500.csv` |
| 2024 | 966 | `Enaho01-2024-200.csv` | `Enaho01A-2024-300.csv` | `Enaho01a-2024-500.csv` |
| 2025 | 1031 | `Enaho01-2025-200.csv` | `Enaho01A-2025-300.csv` | `Enaho01a-2025-500.csv` |

Particularidades (todas resueltas en `R/00_utilidades.R`, usar siempre `ubicar_modulo()` y `leer_enaho()`):
- El nombre cambia de mayúsculas (`Enaho01a` / `Enaho01A`) y el módulo 03 trae además un `…-300A.csv` que **no** se usa.
- Codificación **latin1**. Separador **coma** en 2018–2024 y **punto y coma** en 2025; en 2025 los decimales usan **coma** (`fac500a` = `"150,298"`): convertir con `a_numero()`.
- Leer todo como texto para conservar ceros a la izquierda (`ubigeo`, `conglome`, `vivienda`); los blancos `" "` son NA.
- Los CSV **no traen etiquetas**: los códigos se leen del diccionario PDF de cada carpeta (`etiquetas_diccionario()`).
- **`ocupinf` y `emplpsec` NO existen en 2024 ni 2025** (ni en los CSV ni en el diccionario). Todas las demás variables candidatas tienen el mismo nombre en 2019–2025.

| Módulo | Uso |
|---|---|
| 200 – Características de los miembros del hogar | sexo, edad, parentesco, estado civil, residencia (`p204`–`p206`) |
| 300 – Educación | nivel educativo, lengua materna |
| 500 – Empleo e ingresos | `ocupinf` (objetivo), `ocu500`, rama, tamaño de empresa, horas, factor de expansión |

**Años elegidos: 2019–2023**, unidos en una sola base, con `anio` como variable (son los únicos con `ocupinf`). **Base final (`data/processed/puno_ocupados.csv`): 10 173 casos, de ellos 953 formales (9,4 %) y 9 220 informales (90,6 %)**; informalidad expandida (`fac500a`) 89,4 % (87–91 % según el año), coherente con el ~88 % del IPE. Flujo de casos en `outputs/tablas/limpieza_flujo_casos.csv`: Puno 13 719 → residentes habituales 13 282 → ocupados 10 173. *Nota:* la cifra de la revisión inicial (`01b`), 10 452 ocupados con `ocupinf` y 990 formales (2019 = 2 346, 2020 = 2 118, 2021 = 2 111, 2022 = 2 030, 2023 = 1 847), era **antes del filtro de residentes habituales**; no usarla. Partición: 8 138 entrenamiento / 2 035 prueba (185 formales). 2020 (pandemia) se incluye; probar en el EDA si se comporta distinto. **Decisión cerrada:** 2024–2025 no se usan y no se reconstruye `ocupinf` (habría requerido el módulo 400 de salud y validarla contra 2019–2023). `R/01b_revision_datos.R` sigue revisando 2019–2025 solo para documentar que `ocupinf` falta en esos años.

**Llaves para unir los módulos (nivel persona):** `anio`, `conglome`, `vivienda`, `hogar`, `codperso`.

**Filtros:**
- Departamento Puno: los dos primeros dígitos de `ubigeo` son `"21"`.
- Población ocupada: `ocu500 == 1` (códigos: 1 ocupado, 2 desocupado abierto, 3 desocupado oculto, 4 no PEA; en los datos aparece también 0).
- Residentes habituales: `(p204 == 1 & p205 == 2) | (p204 == 2 & p206 == 1)` (criterio INEI; `p204` miembro del hogar, `p205` ausente 30+ días, `p206` presente 30+ días).

### Códigos que cambian entre años (verificados en los datos de Puno)
- `p300a` (lengua materna): desde 2020 se agregan códigos 10–15 (lenguas amazónicas) y desde 2023 aparece `99` (missing). En Puno prácticamente solo hay 1 quechua, 2 aimara, 4 castellano → agrupar el resto en "otra".
- `p301a` (nivel educativo): códigos 1–12 en todos los años (el diccionario 2023 omite el 3 "primaria incompleta", pero sí está en los datos); `99` desde 2023.
- `ocu500`: los diccionarios de 2021 en adelante no listan los códigos; se toman del de 2019.
- `p507` y `p512a`: mismos códigos en todos los años.

### Variables candidatas

| Variable | Descripción aproximada | Módulo |
|---|---|---|
| `ocupinf` | **Objetivo:** 1 = informal, 2 = formal | 500 |
| `p207` | Sexo | 200 |
| `p208a` | Edad | 200 |
| `p209` | Estado civil | 200 |
| `p203` | Parentesco con el jefe de hogar | 200 |
| `p300a` | Lengua materna (quechua, aimara, castellano…) | 300 |
| `p301a` | Nivel educativo alcanzado | 300 |
| `estrato` | Estrato geográfico; de aquí se deriva área urbana/rural | 200/500 |
| `p506r4` | Rama de actividad (CIIU rev. 4); agrupar en pocas categorías | 500 |
| `p512a` | Tamaño de la empresa (número de trabajadores) | 500 |
| `i513t` / `p513t` | Horas trabajadas en la ocupación principal | 500 |
| `p507` | Categoría ocupacional (ver advertencia de fuga) | 500 |
| `fac500a` | Factor de expansión del módulo 500 | 500 |

### ⚠️ Fuga de información (data leakage)

`ocupinf` se **construye** a partir de otras preguntas del módulo 500. **No usar como predictoras** las variables que la definen: registro en la SUNAT o RUC de la empresa (`p510a1` u otras similares), tipo de contrato, aporte del empleador a EsSalud o seguro de salud, afiliación a sistema de pensiones, etc. Si entran al modelo, este "hace trampa" y logra métricas artificialmente perfectas. `p507` (categoría ocupacional) define parcialmente la clase (el trabajador familiar no remunerado siempre es informal): se puede usar, pero hay que explicarlo y probar el modelo con y sin ella.

Comprobado en Puno 2019–2023 (`outputs/tablas/revision_fuga_ocupinf.csv`, % de informales por categoría):

| Variable | Evidencia | Decisión |
|---|---|---|
| `emplpsec` | derivada de `ocupinf` (vacía en todos los formales) | **excluir** |
| `p510a1` (registro SUNAT) | "no registrado" → 100 % informal | **excluir** |
| `p511a` (tipo de contrato) | sin contrato → 99,6 %; indefinido → 1,5 %; CAS → 0 % | **excluir** |
| `p558a1`–`p558a5` (pensiones) | "no afiliado" → 98,4 % informal | **excluir** |
| `p510` (para quién trabaja: público/privado) | no la define: Adm. pública 24 % informal, privado 91 %; vacía para no asalariados | se puede usar (opcional) |
| `p507` (categoría ocupacional) | TFNR (5) y "otro" (7) → 100 %; independiente → 97 %; empleado → 46 % | usar con cuidado; modelos **con y sin** |
| `p512a` (tamaño de empresa) | no entra en la definición del INEI | se puede usar |

Notas para el modelado (sobre las variables de `puno_ocupados.csv`):
- **Escenario "sin `p507`"**: se excluyen **`categoria_ocup` y `sector`**, porque la categoría `no_asalariado` de `sector` replica `p507` (es exactamente `p507` ∈ {1, 2, 5}). Dejar `sector` metería por la puerta de atrás la información que se quiere sacar.
- **`tamano_empresa`** (22 NA, 0,2 %, todos empleados formales): se imputa con la **moda** en la receta (`step_impute_mode()`), sin crear una categoría propia para los NA.

---

## 6. Modelos a comparar

| Familia | Modelo | Paquete R (tidymodels) |
|---|---|---|
| Línea base | Regresión logística | `glm` |
| Línea base | Árbol de decisión individual | `rpart` |
| Bagging | Bagged trees | `baguette` |
| Bagging | Random Forest | `ranger` |
| Boosting | Gradient Boosting / XGBoost | `xgboost` |
| Boosting | LightGBM (opcional) | `bonsai` + `lightgbm` |
| Ensamble heterogéneo | Stacking | `stacks` |

**Validación:** partición entrenamiento/prueba 80/20 estratificada por `ocupinf` + validación cruzada de 5 o 10 pliegues en entrenamiento, con tuning de hiperparámetros en los modelos principales.
**Desbalance:** probar `themis::step_downsample()` o `step_smote()` dentro de la receta (nunca antes de partir los datos).
**Métricas:** `roc_auc`, `f_meas`, `bal_accuracy`, `sens`, `spec`, `accuracy` (esta última solo como referencia) + matriz de confusión y curvas ROC superpuestas.
**Interpretación:** importancia de variables (`vip`) y, opcionalmente, efectos parciales (`DALEXtra`).
**Semilla fija:** `set.seed(2026)` en todos los scripts.

---

## 7. Estructura del repositorio

```
informalidad-puno-ensambles/
├── README.md               # descripción, instrucciones de reproducción, resultados
├── CLAUDE.md               # este archivo
├── .gitignore              # excluye data/raw/
├── renv.lock               # versiones de paquetes (renv)
├── data/
│   ├── raw/                # CSV originales de la ENAHO por año (NO se suben)
│   └── processed/          # puno_ocupados.csv (sí se sube, es liviano)
├── R/
│   ├── 00_utilidades.R     # ubicar_modulo(), leer_enaho(), etiquetas del diccionario
│   ├── 01_descarga.R       # verifica data/raw/ y descarga solo lo que falta
│   ├── 01b_revision_datos.R # inventario, Puno, ocupinf, etiquetas y fuga
│   ├── 02_limpieza_union.R # une 200+300+500, filtra Puno y ocupados
│   ├── 03_eda.R            # análisis exploratorio
│   ├── 04_preprocesamiento.R
│   ├── 05_modelos_base.R   # logística + árbol
│   ├── 06_bagging_rf.R
│   ├── 07_boosting_stacking.R
│   └── 08_comparacion.R    # tabla de métricas, ROC, importancia
└── outputs/
    ├── figuras/
    └── tablas/
```

**Descarga desde el INEI.** El patrón de URL es:
`https://proyectos.inei.gob.pe/iinei/srienaho/descarga/CSV/<codigo_encuesta>-Modulo<NN>.zip`
(NN = 02, 03, 05; cambiar `CSV` por `STATA` para .dta). Códigos de encuesta tomados de las carpetas existentes: 2018 = 634, 2019 = 687, 2020 = 737, 2021 = 759, 2022 = 784, 2023 = 906, 2024 = 966, 2025 = 1031. `R/01_descarga.R` no descarga nada si el archivo ya existe; la ruta de descarga CSV no se ha probado porque todos los archivos ya estaban.

---

## 8. Plan de commits (proceso de data science, mínimo 8)

1. `init`: estructura del repo, README inicial, `.gitignore`, `renv`
2. `data`: script de descarga de la ENAHO y documentación de la fuente
3. `wrangling`: unión de módulos, filtro Puno + ocupados, base procesada
4. `eda`: análisis exploratorio (distribución de `ocupinf`, cruces con educación, área, sexo, lengua, rama)
5. `preprocessing`: receta, partición estratificada, manejo del desbalance
6. `models-base-bagging`: árbol individual, logística, bagging y Random Forest
7. `models-boosting-stacking`: XGBoost/GBM y stacking
8. `evaluation`: comparación de métricas, ROC, importancia de variables e interpretación
9. `docs`: README final con instrucciones de reproducción y enlace al video

---

## 9. Convenciones

- Lenguaje: **R**, estilo **tidyverse** + **tidymodels**. IDE: **Positron**.
- Leer los .dta con `haven::read_dta()` y convertir las etiquetas con `haven::as_factor()`.
- Nombres de variables nuevas en `snake_case` y en español (`area_rural`, `nivel_educ`, `rama_agrup`).
- Comentarios del código en español; cada script empieza con un encabezado que dice qué hace, qué lee y qué guarda.
- Rutas relativas con `here::here()`.
- Las figuras se guardan en `outputs/figuras/` con `ggsave()` (formato PNG, 300 dpi), listas para el video.

---

## 10. Fuentes para el contexto

- INEI – Microdatos ENAHO: https://proyectos.inei.gob.pe/microdatos/
- INEI (2026). *Población ocupada aumentó 1,5 % en el año 2025 a nivel nacional* (Juliaca 82,3 % de empleo informal): https://www.gob.pe/institucion/inei/noticias/1353666-inei-poblacion-ocupada-aumento-1-5-en-el-ano-2025-a-nivel-nacional/
- Andina / IPE (2026). *Cerca del 90 % de nuevos empleos creados en el último año sería formal* (Puno 88 %): https://andina.pe/agencia/noticia-ipe-cerca-del-90-nuevos-empleos-creados-ultimo-ano-seria-formal-1096894.aspx
- Andina / ComexPerú. *Índice de Competitividad Laboral 2025* (Puno último lugar; informalidad nacional 70,2 %): https://andina.pe/agencia/noticia-comexperu-competitividad-laboral-crecio-18-regiones-1073388.aspx
- MTPE (2025). Definición de empleo informal, exposición ante la Comisión de Trabajo del Congreso: https://www.congreso.gob.pe/Docs/comisiones2025/trabajo/files/exposiciones/so-002-exposicion-01-mtpe-02-09-2025.pdf
- INEI (2025). *Perú: Indicadores del Mercado Laboral a nivel departamental, 2022-2024*: https://www.inei.gob.pe/media/MenuRecursivo/publicaciones_digitales/Est/Lib2029/libro.pdf
