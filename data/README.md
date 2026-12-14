# Datos

## Fuente
**Encuesta Nacional de Hogares (ENAHO) – Condiciones de Vida y Pobreza**, metodología actualizada, periodo anual.
Instituto Nacional de Estadística e Informática (INEI), Perú.
Portal de microdatos: https://proyectos.inei.gob.pe/microdatos/

Los microdatos son públicos y gratuitos.

## Módulos utilizados

| Módulo INEI | Archivo original (CSV) | Contenido | Uso en el proyecto |
|---|---|---|---|
| 02 | `Enaho01-AAAA-200.csv` | Características de los miembros del hogar | sexo, edad, estado civil, parentesco, residencia |
| 03 | `Enaho01A-AAAA-300.csv` | Educación | nivel educativo, lengua materna |
| 05 | `Enaho01a-AAAA-500.csv` | Empleo e ingresos | `ocupinf` (variable objetivo), rama, tamaño de empresa, horas |

**Años:** 2019–2023 (los únicos con la variable `ocupinf`; en 2024 y 2025 el INEI no la publica).

## Carpetas
- `raw/` – CSV originales tal como vienen en los zip del INEI:
  `raw/<año>/<código>-Modulo<NN>/Enaho01[a|A]-<año>-<módulo>.csv`, junto con el diccionario PDF.
  **No se suben a GitHub** por su tamaño.
- `processed/` – base final de trabajadores ocupados de Puno (sí se sube).

## Cómo obtener los datos
```r
source("R/01_descarga.R")       # descarga solo los módulos que falten
source("R/01b_revision_datos.R") # revisa archivos, muestra de Puno y etiquetas
```
Notas de lectura (resueltas en `R/00_utilidades.R`): codificación latin1; el CSV de 2025 usa
punto y coma como separador y coma decimal; los CSV no traen etiquetas (se leen del diccionario PDF).
