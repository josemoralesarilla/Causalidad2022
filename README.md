# Introducción a la Inferencia Causal (2022)

Materiales del curso **Introducción a la Inferencia Causal**, dictado entre abril y agosto de 2022 en la Escuela de Economía de la Universidad Católica Andrés Bello (Caracas, Venezuela) por [José Morales-Arilla](https://josemoralesarilla.com) y Carlos Daboín.

*Course materials (in Spanish) for an undergraduate introduction to causal inference taught at Universidad Católica Andrés Bello in 2022: lecture slides, R code sessions, problem sets and data.*

**Página del curso:** <https://josemoralesarilla.github.io/Causalidad2022/> · **Programa:** [Syllabus.pdf](Syllabus.pdf)

## Sobre el curso

El curso ofrece criterios teóricos y herramientas prácticas para responder preguntas del tipo "¿cuál es el efecto de X sobre Y?" con datos experimentales y observacionales. Está pensado para estudiantes próximos a escribir su tesis de pregrado, con formación previa en estadística, álgebra lineal y análisis de regresión. Todo el material aplicado está en R.

Son quince clases de tres horas, organizadas en cinco bloques. Cada clase teórica se acompaña de una sesión de código (*workshop*), y cada uno de los primeros cuatro bloques cierra con una tarea.

## Qué hay en el repositorio

| Carpeta o archivo | Contenido |
|---|---|
| `Clase0` a `Clase15` | Láminas de cada clase: la fuente en R Markdown (`.Rmd`, hechas con xaringan), la versión HTML lista para ver, las imágenes y, en varias clases, un script `.R` y los datos de los ejemplos. |
| `Workshop 1` a `Workshop 12` | Sesiones de código en R, a cargo de Carlos Daboín: el tutorial en HTML, el script `.R` y los datos que usa. |
| `Tarea1` a `Tarea4` | Enunciado de cada tarea (`.docx`) y los datos necesarios para resolverla. |
| `Syllabus.pdf` | Programa del curso. |
| `index.md`, `_config.yml` | La página del curso, publicada con GitHub Pages desde la rama `gh-pages`. |

No hay láminas de la clase 14 (invitados especiales) ni un workshop 8.

## Clases

Los enlaces abren las láminas en el navegador.

### Bloque 1: Introducción y evidencia experimental

| Clase | Tema | Material adicional en la carpeta |
|---|---|---|
| [0](https://josemoralesarilla.github.io/Causalidad2022/Clase0/Clase0.html) | Sesión de información | |
| [1](https://josemoralesarilla.github.io/Causalidad2022/Clase1/Clase1.html) | Introducción al curso e introducción a R | `Clase1.R` |
| [2](https://josemoralesarilla.github.io/Causalidad2022/Clase2/Clase2.html) | Introducción a la inferencia causal | |
| [3](https://josemoralesarilla.github.io/Causalidad2022/Clase3/Clase3.html) | Evidencia experimental | Versión en PDF; réplica de Bertrand y Mullainathan (2004) en R y Stata, con sus datos (`Mullainathan/`) |

### Bloque 2: Evidencia cuasi-experimental, sección cruzada

| Clase | Tema | Material adicional en la carpeta |
|---|---|---|
| [4](https://josemoralesarilla.github.io/Causalidad2022/Clase4/Clase4.html) | Supuesto de independencia condicional: DAGs, regresión y *matching* | |
| [5](https://josemoralesarilla.github.io/Causalidad2022/Clase5/Clase5.html) | Variables instrumentales | `Clase5.R` |
| [6](https://josemoralesarilla.github.io/Causalidad2022/Clase6/Clase6.html) | Regresión de discontinuidad | `Clase6.R` |

### Bloque 3: Evidencia cuasi-experimental, panel

| Clase | Tema | Material adicional en la carpeta |
|---|---|---|
| [7](https://josemoralesarilla.github.io/Causalidad2022/Clase7/Clase7.html) | Datos de panel | |
| [8](https://josemoralesarilla.github.io/Causalidad2022/Clase8/Clase8.html) | Diferencia en diferencias | `Clase8.R`; datos de salario mínimo de Card y Krueger (`mw_data/`) |
| [9](https://josemoralesarilla.github.io/Causalidad2022/Clase9/Clase9.html) | Controles sintéticos | `Clase9.R`; datos de consumo de tabaco (`ec50_smoking.dta`); guías de laboratorio y lecturas en PDF, entre ellas el estudio de controles sintéticos sobre Hugo Chávez |

### Bloque 4: *Machine learning* y análisis de datos

| Clase | Tema | Material adicional en la carpeta |
|---|---|---|
| [10](https://josemoralesarilla.github.io/Causalidad2022/Clase10/Clase10.html) | *Machine learning* I | `Clase10.R`; datos de movilidad social (`mobility.dta`) |
| [11](https://josemoralesarilla.github.io/Causalidad2022/Clase11/Clase11.html) | *Machine learning* II | `Clase11.R`; muestras de entrenamiento y prueba (`atlas_training.dta`, `atlas_test.dta`) |
| [12](https://josemoralesarilla.github.io/Causalidad2022/Clase12/Clase12.html) | Análisis de datos | |

### Bloque 5: Discusión de la literatura empírica

| Clase | Tema | Material adicional en la carpeta |
|---|---|---|
| [13](https://josemoralesarilla.github.io/Causalidad2022/Clase13/Clase13.html) | Revisión de literatura empírica | |
| 14 | Invitados especiales | Sin material |
| [15](https://josemoralesarilla.github.io/Causalidad2022/Clase15/Clase15.html) | Presentación de los estudiantes | |

## Sesiones de código (workshops)

| Workshop | Tema | Archivos |
|---|---|---|
| 1 | Primeros pasos en R con indicadores del Banco Mundial | Script, láminas en PDF, datos (`data/`) |
| 2 | Limpieza de datos (dplyr, janitor, stringr, tidyr) y gráficos | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%202/Workshop_02_rmarkdown.html), script de práctica, láminas en PDF, datos |
| 3 | Evidencia experimental: el experimento STAR de Tennessee | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%203/Workshop_03_rmarkdown.html), script |
| 4 | Selección en observables: LaLonde (1986) y los programas de entrenamiento laboral | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%204/Workshop_04_rmarkdown.html), script |
| 5 | Variables instrumentales: retornos de la educación y salud infantil | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%205/Workshop_05_rmarkdown.html), script, datos (`QOB.dta`, `pesoalnacer.dta`) |
| 6 | Regresión de discontinuidad: elecciones cerradas (Lee, Moretti y Butler, 2004) | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%206/Workshop_06_rmarkdown.html), script |
| 7 | Datos de panel: el modelo económico del crimen | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%207/Workshop_07_rmarkdown.html), script, datos (`cornwell.csv`) |
| 9 | Controles sintéticos: construcción de prisiones y encarcelamiento de minorías, con pruebas placebo | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%209/Workshop_09_rmarkdown.html), script, `.Rmd` |
| 10 | *Machine learning* supervisado: el *trade-off* sesgo-varianza y la regularización | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%2010/Workshop_10_rmarkdown.html), script, `.Rmd` |
| 11 | Modelos de clasificación | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%2011/Workshop_11_rmarkdown.html) |
| 12 | Taller final: "Everything is data" | [Tutorial](https://josemoralesarilla.github.io/Causalidad2022/Workshop%2012/Workshop_12_rmarkdown.html) |

## Tareas

| Tarea | Tema | Datos incluidos |
|---|---|---|
| 1 | Efecto promedio del tratamiento y evidencia experimental, con el experimento *Moving to Opportunity* (Ludwig et al., 2013) | `mto.dta` y su descripción en PDF |
| 2 | Correlación y causalidad en el debate sobre los mandatos de mascarillas, DAGs y métodos de sección cruzada | `tutoring.csv` |
| 3 | El efecto económico de la elección de Hugo Chávez: antes y después, diferencia en diferencias y controles sintéticos | `mpdta.rda`, `od.csv` y el estudio de referencia en PDF |
| 4 | Análisis de datos: un reporte de seguridad ciudadana con datos abiertos de Chicago | Crímenes de 2022, estaciones y distritos policiales (con sus mapas), redes de personajes de *Game of Thrones* (`GoT/`) y una encuesta anónima del curso |

## Cómo usar el material

1. Para leer las láminas y los tutoriales basta con seguir los enlaces de arriba.
2. Para correr el código, descarga o clona el repositorio y abre el proyecto de RStudio (`.Rproj`) de la clase correspondiente, de modo que las rutas a los datos funcionen. Los workshops no tienen proyecto propio: fija su carpeta como directorio de trabajo.
3. Los paquetes de R necesarios se cargan con `library()` en cada script o `.Rmd`; instala los que falten antes de correrlo.

## Créditos

El diseño del curso se apoya en *Causal Inference: The Mixtape* (Scott Cunningham), *The Effect* (Nick Huntington-Klein), *Learning Microeconometrics with R* (Christopher Adams), *Mostly Harmless Econometrics* (Joshua Angrist y Jörn-Steffen Pischke) y *An Introduction to Statistical Learning* (James et al.), y en materiales docentes de Grant McDermott, Ed Rubin y Paul Goldsmith-Pinkham. Los datos de réplica pertenecen a los autores de los estudios originales.
