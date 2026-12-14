# Diccionario de variables: `puno_ocupados.csv`

Trabajadores ocupados (`ocu500 == 1`), residentes habituales, del departamento de Puno,
ENAHO 2019–2023 (INEI). Una fila por persona: **10 173 casos**. Generado por `R/02_limpieza_union.R`.

Al leer el CSV, volver a declarar los factores con el orden de niveles de esta tabla
(en `informal`, **"informal" es el primer nivel** porque yardstick lo toma como evento).
Las celdas vacías son NA: no se imputó nada en este paso.

Variables excluidas por **fuga** (construyen `ocupinf`): `emplpsec`, `p510a1`, `p511a`, `p558a1`–`p558a5`.

| Variable | Descripción | Origen en la ENAHO | Categorías (n) | % NA |
|---|---|---|---|---|
| `anio` | Año de la encuesta | Carpeta del año | numérica: mín. 2019, mediana 2021, máx. 2023 | 0 |
| `conglome` | Conglomerado (llave) | CONGLOME | texto (identificador) | 0 |
| `vivienda` | Vivienda (llave) | VIVIENDA | texto (identificador) | 0 |
| `hogar` | Hogar (llave) | HOGAR | texto (identificador) | 0 |
| `codperso` | Persona dentro del hogar (llave) | CODPERSO | texto (identificador) | 0 |
| `ubigeo` | Ubigeo distrital (21xxxx = Puno) | UBIGEO, mód. 500 | texto (identificador) | 0 |
| `fac500a` | Factor de expansión. SOLO descriptivos, NO predictora | FAC500A, mód. 500 | numérica: mín. 1.238485, mediana 270.1624, máx. 3173.394 | 0 |
| `informal` | OBJETIVO: empleo informal en la ocupación principal (primer nivel = evento) | OCUPINF, mód. 500 (1 = informal, 2 = formal) | informal (9220); formal (953) | 0 |
| `sexo` | Sexo | P207, mód. 200 | hombre (4829); mujer (5344) | 0 |
| `edad` | Edad en años cumplidos | P208A, mód. 200 (99 -> NA) | numérica: mín. 14, mediana 46, máx. 97 | 0 |
| `estado_civil` | Estado civil agrupado | P209, mód. 200 (1–2 conviviente/casado; 3–5 separado/divorciado/viudo; 6 soltero) | soltero (2338); conviviente_casado (6012); separado_divorciado_viudo (1823) | 0 |
| `jefe_hogar` | 1 = jefe(a) del hogar, 0 = otro | P203 == 1, mód. 200 | 0 (5137); 1 (5036) | 0 |
| `lengua_materna` | Lengua materna agrupada | P300A, mód. 300 (1 quechua, 2 aimara, 4 castellano, resto otra; 99 -> NA) | castellano (2167); quechua (4612); aimara (3379); otra (14) | 0 |
| `nivel_educ` | Nivel educativo alcanzado agrupado | P301A, mód. 300 (1–2 / 3–4 / 5–6 / 7–8 / 9–11; 12 básica especial y 99 -> NA) | sin_nivel_inicial (760); primaria (3502); secundaria (3905); sup_no_univ (831); sup_univ (1172) | 0 |
| `area` | Área de residencia | ESTRATO, mód. 500 (1–5 urbana, 6–8 rural) | urbana (3844); rural (6329) | 0 |
| `categoria_ocup` | Categoría ocupacional. Define parcialmente la clase: modelos con y sin ella | P507, mód. 500 (6 trabajador del hogar y 7 otro -> otro) | empleador (187); independiente (5030); empleado (1124); obrero (1778); familiar_no_remunerado (1962); otro (92) | 0 |
| `sector` | Para quién trabaja (no_asalariado = no se pregunta) | P510, mód. 500 (1–3 público; 5–7 privado) + P507 (6 trabajador del hogar -> privado; 1, 2, 5 -> no_asalariado) | privado (2268); publico (726); no_asalariado (7179) | 0 |
| `tamano_empresa` | Personas que laboran en el negocio o empresa | P512A, mód. 500 (1 / 2–3 / 4–5; 9 o vacío -> NA) | hasta_20 (9110); 21_a_100 (200); mas_de_100 (841) | 0.2 |
| `rama` | Rama de actividad agrupada | P506R4 (CIIU rev. 4), mód. 500, por división: 01–03, 05–09, 10–33, 41–43, 45–47, 49–53 y 58–63, resto | agropecuario_pesca (5634); mineria (243); manufactura (585); construccion (611); comercio (1188); transporte_comunicaciones (410); servicios (1502) | 0 |
| `horas_semana` | Horas trabajadas la semana pasada en la ocupación principal (imputadas por el INEI) | I513T, mód. 500 | numérica: mín. 0, mediana 33, máx. 111 | 0 |
| `tamano_hogar` | Miembros del hogar (residentes habituales sin trabajador del hogar ni pensionista) | Calculado del mód. 200 | numérica: mín. 1, mediana 3, máx. 15 | 0 |
