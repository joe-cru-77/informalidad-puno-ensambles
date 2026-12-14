# Modelos de ensamble para predecir la informalidad laboral en Puno

![R](https://img.shields.io/badge/R-4.6.1-276DC3?logo=r&logoColor=white)
![Positron](https://img.shields.io/badge/IDE-Positron-4A90D9)
![tidymodels](https://img.shields.io/badge/tidymodels-ML-F7931E)

Comparación de **modelos de ensamble** (Bagging, Random Forest, Boosting, Voting y
Stacking) con un **árbol de decisión individual** y una **regresión logística** para
clasificar el empleo informal de los trabajadores de Puno, con microdatos reales de la
ENAHO 2019–2023 (INEI). Todo está en **R** con **tidymodels** y se desarrolló en
**Positron**.

- **Video de la exposición:** _(enlace pendiente)_
- **Tema asignado:** Modelos de ensamble

---

## 1. Problemática

En el Perú alrededor de 7 de cada 10 trabajadores tienen empleo informal. **Puno está
entre las regiones más afectadas:** según el IPE su informalidad ronda el 88 %, la
segunda más alta del país. En 2025 Juliaca fue la ciudad con mayor tasa de empleo
informal entre las que mide el INEI (82,3 %). Tener un empleo informal significa
trabajar sin seguro de salud pagado por el empleador, sin pensión y sin protección
laboral.

**Pregunta:** ¿qué tan bien predicen los modelos de ensamble la condición de
informalidad de los trabajadores de Puno frente a un modelo individual, y qué factores
están más asociados a ella?

**Definición (INEI / MTPE).** Tiene empleo informal quien es patrono o independiente
con un negocio no registrado en la SUNAT, asalariado sin seguridad social pagada por su
empleador, o trabajador familiar no remunerado. La ENAHO ya trae esta clasificación en
la variable `ocupinf` del módulo 500.

## 2. Datos

| | |
|---|---|
| Fuente | INEI – ENAHO, Condiciones de Vida y Pobreza, anual (metodología actualizada) |
| Años | 2019–2023, unidos en una sola base (`ocupinf` no existe en 2024 ni 2025) |
| Módulos | 200 (miembros del hogar), 300 (educación) y 500 (empleo) |
| Población | Ocupados (`ocu500 = 1`), residentes habituales, de Puno (`ubigeo` empieza con 21) |
| Casos | **10 173 trabajadores: 9 220 informales (90,6 %) y 953 formales (9,4 %)** |
| Informalidad expandida (`fac500a`) | 89,4 % (coherente con el ~88 % del IPE) |

**Predictoras (13):** sexo, edad, estado civil, jefe de hogar, lengua materna, nivel
educativo, área urbana/rural, categoría ocupacional (`p507`), sector público/privado,
tamaño de empresa, rama de actividad, horas trabajadas y tamaño del hogar.

**Fuga de información.** `ocupinf` se construye con otras preguntas del módulo 500. Por
eso se **excluyeron** el registro en la SUNAT, el tipo de contrato, la afiliación a
pensiones y `emplpsec`. Con ellas el modelo "haría trampa"
(ver `outputs/tablas/revision_fuga_ocupinf.csv`). La categoría ocupacional (`p507`)
define parcialmente la clase (el trabajador familiar no remunerado siempre es
informal). Por eso todos los modelos se entrenaron en dos escenarios: **completo** y
**sin `p507`**, que también deja fuera `sector`, porque esta replica parte de `p507`.

## 3. Método

```mermaid
flowchart LR
    A["ENAHO 2019–2023<br/>módulos 200, 300 y 500"] --> B["Unión y filtros<br/>Puno · residentes · ocupados"]
    B --> C["EDA"]
    C --> D["Preprocesamiento<br/>partición 80/20 · CV 5 pliegues · recetas"]
    D --> E1["Base<br/>logística · árbol"]
    D --> E2["Bagging<br/>bagged trees · RF"]
    D --> E3["Boosting<br/>C5.0 · XGBoost"]
    E1 & E2 & E3 --> E4["Voting"]
    E1 & E2 & E3 --> E5["Stacking"]
    E1 & E2 & E3 & E4 & E5 --> F["Evaluación en el test<br/>métricas · umbral · interpretación"]
    F --> G["Modelo final<br/>RF + umbral de Youden"]
```

1. **Partición** 80/20 estratificada por la clase: 8 138 casos de entrenamiento y 2 035
   de prueba. El test se usó **una sola vez**, en el script 07.
2. **Validación cruzada** de 5 pliegues estratificados en el entrenamiento, con ajuste
   de hiperparámetros por búsqueda en grilla (`tune`, `workflowsets`).
3. **Modelos**

   | Familia | Modelo | Paquete |
   |---|---|---|
   | Línea base | Regresión logística | `glm` |
   | Línea base | Árbol de decisión | `rpart` |
   | Bagging | Bagged trees (50 árboles) | `baguette` |
   | Bagging | Random Forest (500 árboles) | `ranger` |
   | Boosting | C5.0 (boosting tipo AdaBoost) | `C50` |
   | Boosting | XGBoost con parada temprana | `xgboost` |
   | Heterogéneo | Voting suave (logística + RF + XGBoost) | promedio de probabilidades |
   | Heterogéneo | Stacking (metamodelo lasso) | `stacks` |

4. **Desbalance de clases:** submuestreo de la clase mayoritaria dentro de la receta
   (`themis::step_downsample`), y como alternativa, **ajuste del umbral** de
   clasificación (`probably`, J de Youden calculada sobre las predicciones de CV).
5. **Métricas:** AUC-ROC, PR-AUC de la clase formal, exactitud balanceada, sensibilidad
   (recall de informales), especificidad (recall de formales), F1 de formales y
   exactitud (esta última solo como referencia). Los IC 95 % del test se obtienen por
   bootstrap con 500 réplicas.
6. **Interpretación:** importancia por permutación (`DALEX`) y dependencia parcial.

Semilla fija: `set.seed(2026)` en todos los scripts.

## 4. Resultados

### Validación cruzada (escenario completo, media de 5 pliegues)

| Modelo | AUC | Exactitud balanceada |
|---|---|---|
| Regresión logística | 0,970 | 0,836 |
| Árbol de decisión | 0,945 | 0,838 |
| Bagged trees | 0,967 | 0,845 |
| Random Forest | 0,975 | 0,840 |
| Random Forest + submuestreo | 0,973 | 0,905 |
| C5.0 boosting | 0,975 | 0,855 |
| XGBoost | 0,970 | 0,838 |
| XGBoost + submuestreo | 0,967 | 0,904 |
| Voting suave | 0,976 | 0,840 |
| Stacking | 0,976 | 0,828 |

Sin `p507` el AUC baja solo entre 0,003 y 0,008 (Random Forest: 0,969). El modelo no
depende de esa variable para funcionar. El stacking se queda con 4 miembros: bagged
trees, dos configuraciones de RF y la logística. El árbol y XGBoost recibieron peso 0.

### Conjunto de prueba (n = 2 035; 185 formales)

| Modelo | AUC [IC 95 %] | PR-AUC formal | Exactitud balanceada [IC 95 %] | Recall informales | Recall formales | F1 formales | Exactitud |
|---|---|---|---|---|---|---|---|
| Regresión logística | 0,972 [0,964–0,980] | 0,762 | 0,831 [0,798–0,867] | 0,980 | 0,681 | 0,724 | 0,953 |
| Árbol de decisión | 0,953 [0,933–0,970] | 0,803 | 0,848 [0,817–0,882] | 0,978 | 0,719 | 0,741 | 0,954 |
| Random Forest | 0,977 [0,969–0,984] | **0,833** | 0,843 [0,809–0,880] | 0,989 | 0,697 | 0,770 | 0,962 |
| **Random Forest + umbral Youden** | 0,977 [0,969–0,984] | 0,833 | **0,913** [0,892–0,934] | 0,907 | **0,919** | 0,645 | 0,908 |
| Random Forest + submuestreo | 0,974 [0,966–0,982] | 0,795 | **0,915** [0,895–0,936] | 0,911 | **0,919** | 0,655 | 0,912 |
| C5.0 boosting | 0,975 [0,967–0,983] | 0,815 | 0,850 [0,816–0,883] | 0,986 | 0,714 | 0,772 | 0,962 |
| XGBoost | 0,973 [0,964–0,981] | 0,797 | 0,844 [0,812–0,880] | 0,984 | 0,703 | 0,756 | 0,959 |
| Voting suave | 0,977 [0,970–0,984] | 0,807 | 0,844 [0,811–0,880] | 0,986 | 0,703 | 0,762 | 0,960 |
| Stacking | **0,978** [0,970–0,985] | 0,819 | 0,840 [0,807–0,879] | 0,988 | 0,692 | 0,764 | 0,961 |

**No hay sobreajuste.** Las métricas del test difieren de la CV en menos de 0,01 de AUC
y 0,012 de exactitud balanceada, y el orden de los modelos se mantiene
(`outputs/tablas/test_vs_cv.csv`).

**Modelo final:** Random Forest con umbral de Youden (P(informal) ≥ 0,91), guardado en
`outputs/modelos/modelo_final.rds`. Se eligió con la CV, no con el test. Stacking y
voting le ganan por menos de un error estándar, así que, por la regla de un error
estándar, se queda el modelo más simple.

![Curvas ROC](outputs/figuras/test_roc.png)
![Matrices de confusión](outputs/figuras/test_matrices_confusion.png)
![Umbral](outputs/figuras/test_umbral_rf.png)
![Importancia](outputs/figuras/test_importancia_permutacion.png)
![Dependencia parcial](outputs/figuras/test_dependencia_parcial.png)

## 5. Conclusiones

1. **La exactitud engaña.** Con umbral 0,5 todos los modelos superan el 95 % de
   exactitud, pero ninguno detecta más del 72 % de los formales. Decir "todos son
   informales" ya acertaría en el 91 % de los casos. Por eso conviene comparar con AUC,
   exactitud balanceada y recall de la clase minoritaria.
2. **Los ensambles superan al árbol individual** (AUC 0,953 frente a 0,973–0,978),
   aunque entre ellos las diferencias son mínimas y sus IC 95 % se superponen. Combinar
   modelos distintos (stacking) casi no mejora a un buen Random Forest.
3. **Ajustar el umbral ≈ submuestrear.** Con el umbral de Youden, elegido en la CV, el
   RF detecta el 92 % de los formales (exactitud balanceada 0,913), igual que el RF con
   submuestreo (0,915), sin reentrenar el modelo. El costo es bajar de 99 % a 91 % el
   recall de los informales.
4. **Las variables con más peso en las predicciones** son la rama de actividad, el
   tamaño de la empresa y el nivel educativo, seguidas de la categoría ocupacional, el
   sector y la edad. Sexo, lengua materna y tamaño del hogar aportan poco una vez
   conocidas las anteriores.
5. **Asociaciones, no causas.** Según el modelo, los trabajadores de empresas de más de
   100 personas tienen una probabilidad predicha de ser formales de ~32 %, frente a ~6 %
   en empresas de hasta 20. Con educación superior universitaria la probabilidad
   predicha es ~13 %, frente a ~5 % sin nivel o con inicial. En agropecuario y pesca es
   ~6 %. La dependencia parcial **no implica causalidad**: describe asociaciones en
   datos observacionales, y estas variables están correlacionadas entre sí. Aun así,
   señala a la microempresa y al agro como los grupos donde focalizar las políticas de
   formalización.

## 6. Limitaciones

- **No incluye 2024 ni 2025.** El INEI no publica `ocupinf` (ni `emplpsec`) en esas
  ediciones de la ENAHO. Reconstruirla habría exigido replicar la definición con el
  módulo de salud y validarla contra 2019–2023, así que el análisis llega hasta 2023.
- **Los modelos se entrenan sin el factor de expansión (`fac500a`).** Predicen y se
  evalúan sobre la muestra, no sobre la población de Puno. Las proporciones expandidas
  (89,4 % de informalidad) solo se usan en la descripción, y las métricas no son
  estimaciones poblacionales ni consideran el diseño muestral complejo de la encuesta.
- **Asociación, no causalidad.** La importancia de variables y la dependencia parcial
  describen lo que aprendió el modelo con datos observacionales. No dicen qué pasaría
  si se cambiara la educación o el tamaño de empresa de un trabajador.
- **Desbalance 90/10.** Solo hay 953 formales (185 en el test), así que las métricas de
  la clase formal son más inestables (IC más anchos), y el umbral elegido depende de
  cómo se pesen los dos tipos de error.
- **Un solo departamento.** Los resultados valen para los ocupados de Puno. No se
  pueden extrapolar a otras regiones, cuya estructura productiva y nivel de
  informalidad son distintos.

## 7. Cómo reproducir

**Requisitos:** R 4.6.1 y, de preferencia, Positron o RStudio. Las versiones exactas de
los paquetes están en `renv.lock`.

```r
# 1. Clonar el repositorio y abrir la carpeta como proyecto
# 2. Instalar los paquetes con las versiones registradas
install.packages("renv")
renv::restore()
```

**Datos.** Los CSV originales de la ENAHO no se suben al repositorio (`data/raw/` está
en `.gitignore`). `R/01_descarga.R` descarga desde el portal del INEI solo los módulos
que falten:

```
https://proyectos.inei.gob.pe/iinei/srienaho/descarga/CSV/<código>-Modulo<NN>.zip
```

Códigos de encuesta: 2019 = 687, 2020 = 737, 2021 = 759, 2022 = 784, 2023 = 906
(módulos 02, 03 y 05). Los archivos quedan en
`data/raw/<año>/<código>-Modulo<NN>/`. También se pueden bajar a mano desde
<https://proyectos.inei.gob.pe/microdatos/>.

**Opción 1: todo de una vez con `ejecutar_todo.R`** (desde la raíz del proyecto).

```r
source("ejecutar_todo.R")        # en Positron o RStudio
```

```
Rscript ejecutar_todo.R           # en la terminal
Rscript ejecutar_todo.R 05        # empezar desde R/05_...
```

Corre en orden los scripts `01b` a `07`, cada uno en un entorno limpio, y al final
muestra el tiempo de cada uno. **Si `data/raw/` no tiene los CSV de la ENAHO, avisa y
empieza desde `R/04_preprocesamiento.R`** con `data/processed/puno_ocupados.csv`, que
sí está en el repositorio. **Tiempo total aproximado: ~15 min** (14,4 min medidos con
8 procesos en paralelo; casi todo en los scripts 05 y 06).

**Opción 2: script por script**, en este orden:

| Script | Qué hace | Guarda | Tiempo |
|---|---|---|---|
| `R/00_utilidades.R` | Funciones de lectura (se carga desde los demás) | — | — |
| `R/01_descarga.R` | Verifica `data/raw/` y descarga lo que falta | `data/raw/` | — |
| `R/01b_revision_datos.R` | Inventario de archivos, `ocupinf` en Puno, diagnóstico de fuga | `outputs/tablas/revision_*.csv` | 0,5 min |
| `R/02_limpieza_union.R` | Une los módulos 200 + 300 + 500, filtra Puno y ocupados | `data/processed/puno_ocupados.csv` | 0,2 min |
| `R/03_eda.R` | Análisis exploratorio | `outputs/figuras/eda_*.png` | 0,1 min |
| `R/04_preprocesamiento.R` | Partición, pliegues de CV y recetas | `outputs/modelos/preparacion.rds` | < 0,1 min |
| `R/05_modelos_base_bagging.R` | Logística, árbol, bagged trees y RF | `res_base_bagging.rds`, `cv_base_bagging.*` | 2,2 min |
| `R/06_boosting_stacking.R` | C5.0, XGBoost, voting y stacking | `res_boosting_stacking.rds`, `stack_final.rds`, `cv_todos_modelos.*` | 9,3 min |
| `R/07_evaluacion.R` | Evaluación en el test, umbral, interpretación y conclusiones | `modelo_final.rds`, `test_*.csv`, `test_*.png` | 2,0 min |

Los tiempos son de una ejecución completa con `ejecutar_todo.R`. Varían según el equipo.

- **Atajo sin datos crudos:** `data/processed/puno_ocupados.csv` y los `.rds` de
  `outputs/modelos/` están en el repositorio, así que se puede empezar desde
  `R/03_eda.R`, desde `R/04_preprocesamiento.R` o directamente desde `R/07_evaluacion.R`.
- **Paralelismo:** los scripts 05 y 06 entrenan en paralelo (`future`, hasta 8
  procesos). Con menos núcleos tardan más.
- **Reproducibilidad:** con `set.seed(2026)` y las versiones de `renv.lock`, al volver
  a correr todo se obtienen las mismas tablas y figuras.

**Usar el modelo final**

```r
modelo <- readRDS("outputs/modelos/modelo_final.rds")
prob <- predict(modelo$workflow, nuevos_datos, type = "prob")
clase <- ifelse(prob$.pred_informal >= modelo$umbral, "informal", "formal")
```

## 8. Estructura del repositorio

```
├── R/                    # scripts 00–07 (en orden)
├── data/
│   ├── raw/              # CSV de la ENAHO (no se suben)
│   └── processed/        # puno_ocupados.csv y diccionario de variables
├── outputs/
│   ├── figuras/          # PNG a 300 dpi (eda_*, cv_*, stacking_*, test_*)
│   ├── tablas/           # CSV de resultados
│   └── modelos/          # .rds de resultados y modelo final
├── ejecutar_todo.R       # corre todo el flujo (01b → 07) y mide tiempos
├── renv.lock             # versiones de los paquetes
└── README.md
```

## 9. Fuentes

- INEI – Microdatos ENAHO: <https://proyectos.inei.gob.pe/microdatos/>
- INEI (2026). *Población ocupada aumentó 1,5 % en el año 2025 a nivel nacional*
  (Juliaca 82,3 % de empleo informal):
  <https://www.gob.pe/institucion/inei/noticias/1353666-inei-poblacion-ocupada-aumento-1-5-en-el-ano-2025-a-nivel-nacional/>
- Andina / IPE (2026). *Cerca del 90 % de nuevos empleos creados en el último año sería
  formal* (Puno 88 %):
  <https://andina.pe/agencia/noticia-ipe-cerca-del-90-nuevos-empleos-creados-ultimo-ano-seria-formal-1096894.aspx>
- Andina / ComexPerú. *Índice de Competitividad Laboral 2025*:
  <https://andina.pe/agencia/noticia-comexperu-competitividad-laboral-crecio-18-regiones-1073388.aspx>
- MTPE (2025). Definición de empleo informal:
  <https://www.congreso.gob.pe/Docs/comisiones2025/trabajo/files/exposiciones/so-002-exposicion-01-mtpe-02-09-2025.pdf>
- INEI (2025). *Perú: Indicadores del Mercado Laboral a nivel departamental, 2022-2024*:
  <https://www.inei.gob.pe/media/MenuRecursivo/publicaciones_digitales/Est/Lib2029/libro.pdf>

## 10. Autor

- **Nombre:** JOEL ANTONI QUISPE CRUZ
- **Código:** 231213
- **Curso:** CIENCIA DE DATOS I
- **Docente:** FRED TORRES CRUZ
- FINESI – UNA Puno, 2026-II
