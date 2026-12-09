# El Dengue en Colombia

App de Shiny del proyecto de **Modelos Probabilísticos** (Grupo 35, Universidad de los Andes).
Modela la propagación del dengue y el costo de atenderlo en tres fases:

| Fase | Modelo | Pregunta |
|---|---|---|
| I | CMTC de nacimiento y muerte por departamento | ¿Cuántos infectados habrá en el largo plazo y cuánto cuesta atenderlos al mes? |
| II · vectores | CMTC de reservorios infectados por municipio | ¿Cuántos equipos de saneamiento asignar? ¿Cuándo se llega a emergencia sanitaria? |
| II · etapas | Cadena de Markov absorbente en tiempo discreto | ¿Cuántos días con síntomas y cuánto cuesta el tratamiento por persona? |
| III | Programación dinámica estocástica (12 meses, 180 estados) | ¿Qué zona intervenir cada mes? |

## Cómo correrla

```r
install.packages(c("shiny", "shinydashboard", "plotly", "DT", "readxl",
                   "fitdistrplus", "triangle", "scales", "ggplot2"))
shiny::runApp()
```

En las fases I y II la app pide un Excel con los datos (la segunda columna es la que se usa).
Hay archivos de ejemplo en `data/ejemplos/`.

## Estructura

```
app.R                        interfaz y servidor
R/markov.R                   estado estable y tiempos esperados de cadenas de nacimiento y muerte
R/fase1.R, fase2.R, fase3.R  modelos de cada fase
R/graficos.R                 estilo de gráficas, tablas y componentes de la interfaz
www/estilos.css              estilo visual
data/transiciones_clinicas.csv  conteos de transiciones entre etapas clínicas
data/ejemplos/               archivos de entrada de ejemplo
data-raw/                    datos originales y el script que genera data/
```

`data/transiciones_clinicas.csv` sale de `data-raw/ABS.xlsm` (71 mil registros) con
`Rscript data-raw/preparar_datos.R`; así la app no tiene que leer el Excel de 8 MB al arrancar.

## Autores

Grupo 35 · Modelos Probabilísticos, Universidad de los Andes (2020), entre ellos
Mauricio Ricardo Delgado y Diego Alejandro Suárez Rodríguez.
