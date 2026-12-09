# El Dengue en Colombia · Proyecto de Modelos Probabilísticos (Grupo 35)
# Los modelos están en R/ (Shiny carga esa carpeta sola) y el estilo en www/.

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)

# Cálculos que no dependen del usuario: una sola vez al iniciar la app,
# compartidos entre todas las sesiones
matrizEtapas <- matrizClinica()
resumenEtapas <- tablaEtapas(matrizEtapas)
sensEtapas <- sensibilidadConvalecencia(matrizEtapas)
politica <- politicaOptima()

MSJ_F1 <- "Cargue el archivo de tiempos de recuperación"
MSJ_F2 <- "Cargue el archivo de información de saneamiento"

INDICADORES_F2 <- list(
  esperado = list(titulo = "Reservorios infectados en el largo plazo",
                  eje = "Reservorios infectados", formato = ",.1f", hover = "%{y:,.1f}"),
  tiempo   = list(titulo = "Días para decretar la primera emergencia",
                  eje = "Tiempo (días)", formato = ",.2f", hover = "%{y:,.2f} días"),
  costo    = list(titulo = "Costos de limpieza mensuales en el largo plazo",
                  eje = "Costo (COP)", formato = "$,.0f", hover = "$%{y:,.0f}")
)

archivoExcel <- function(id, etiqueta) {
  fileInput(id, etiqueta, accept = ".xlsx", buttonLabel = "Buscar…", placeholder = "Ningún archivo")
}

# ---------------------------------------------------------------------------
# Interfaz
# ---------------------------------------------------------------------------
ui <- dashboardPage(
  skin = "blue", title = "El Dengue en Colombia",
  dashboardHeader(title = span(icon("virus"), " El Dengue en Colombia"), titleWidth = 280),
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      menuItem("Fase I · Costos de atención", tabName = "fase1", icon = icon("bed-pulse")),
      menuItem("Fase II", icon = icon("truck-medical"), startExpanded = TRUE,
               menuSubItem("Propagación de vectores", tabName = "vectores", icon = icon("bug")),
               menuSubItem("Etapas clínicas", tabName = "etapas", icon = icon("heart-pulse"))),
      menuItem("Fase III · Política óptima", tabName = "fase3", icon = icon("route"))
    ),
    hr(),
    div(class = "sidebar-nota", icon("circle-info"),
        " Cargue los archivos de Excel en las fases I y II para ver los resultados.")
  ),
  dashboardBody(
    tags$head(tags$link(rel = "stylesheet", href = "estilos.css")),
    tabItems(

      tabItem(
        tabName = "fase1",
        encabezado("Fase I", "Costos de atención por departamento",
                   "Cadenas de Markov en tiempo continuo para el número de personas infectadas en Meta, Tolima, Huila y Santander, y el costo mensual promedio de atenderlas en el largo plazo."),
        fluidRow(
          caja("Datos de recuperación", "file-arrow-up", width = 4,
               archivoExcel("archivoRecuperacion", "Archivo de tiempos de recuperación (.xlsx)")),
          caja("Costos indirectos del tratamiento", "money-bill-wave", width = 8,
               fluidRow(
                 column(6,
                        numericInput("indAmbPac", "Paciente ambulatorio ($)", 391300, step = 1000),
                        numericInput("indGraPac", "Paciente hospitalizado ($)", 680050, step = 1000)),
                 column(6,
                        numericInput("indAmbCui", "Cuidador ambulatorio ($)", 298550, step = 1000),
                        numericInput("indGraCui", "Cuidador hospitalizado ($)", 406700, step = 1000))),
               actionButton("guardarCostos", "Guardar costos", icon = icon("floppy-disk"), class = "accion"))
        ),
        fluidRow(
          caja("Costo mensual promedio", "table", width = 4, DTOutput("tablaCostosF1")),
          do.call(tabBox, c(
            list(width = 8, title = "Personas infectadas en el largo plazo", side = "right", selected = "Meta"),
            lapply(c("Todos", rev(DEPARTAMENTOS$departamento)), function(d)
              tabPanel(d, plotlyOutput(paste0("infectados", d), height = 380)))))
        )
      ),

      tabItem(
        tabName = "vectores",
        encabezado("Fase II", "Propagación de vectores",
                   "Reservorios infectados en Barbosa, Lebrija, Rionegro y Socorro según el número de equipos de saneamiento asignados a cada municipio."),
        fluidRow(
          caja("Controles", "sliders", width = 5,
               archivoExcel("archivoSaneamiento", "Archivo de información de saneamiento (.xlsx)"),
               sliderInput("equipos", "Equipos sanitarios por municipio", min = 1, max = 18, value = 10, width = "100%"),
               checkboxInput("verPvalor", "Mostrar p-value del ajuste exponencial"),
               conditionalPanel("input.verPvalor", div(class = "pvalor", verbatimTextOutput("pvalor")))),
          caja("Estadísticas descriptivas", "chart-simple", width = 7, DTOutput("tablaDescriptivas"))
        ),
        fluidRow(
          tabBox(width = 12, title = "Análisis de datos", side = "right", selected = "Análisis municipios",
                 tabPanel("Distribución en el largo plazo", plotlyOutput("graficoReservorios", height = 400)),
                 tabPanel("Análisis municipios", DTOutput("tablaMunicipios")))
        ),
        fluidRow(
          caja("Análisis de sensibilidad", "bullseye", width = 4,
               radioButtons("indicador", "Indicador a visualizar",
                            choiceNames = unname(sapply(INDICADORES_F2, `[[`, "titulo")),
                            choiceValues = names(INDICADORES_F2))),
          caja("Sensibilidad al número de equipos", "chart-line", width = 8,
               plotlyOutput("graficoSensibilidad", height = 360))
        )
      ),

      tabItem(
        tabName = "etapas",
        encabezado("Fase II", "Etapas clínicas del dengue",
                   "Cadena de Markov absorbente construida con el historial médico de los pacientes: tiempo con síntomas y costo del tratamiento."),
        fluidRow(
          caja("Resultados", "table", width = 5, DTOutput("tablaEtapas")),
          caja("Costo total vs. probabilidad de que un convaleciente supere la enfermedad", "chart-line",
               width = 7, plotlyOutput("graficoConvalecencia", height = 340))
        )
      ),

      tabItem(
        tabName = "fase3",
        encabezado("Fase III", "Política óptima de intervención",
                   "Programación dinámica estocástica sobre 12 meses: en cada mes y estado de las cuatro zonas se elige qué zona intervenir para minimizar los nuevos casos."),
        fluidRow(
          caja("Casos esperados según el estado inicial", "map-location-dot",
               selectInput("estadoInicial", "Estado inicial (Zona 1; Zona 2; Zona 3; Zona 4)",
                           choices = ESTADOS, selected = ESTADOS[length(ESTADOS)], width = "100%"),
               plotlyOutput("casosEsperados", height = 220)),
          caja("Decisión óptima", "wand-magic-sparkles",
               selectInput("estadoActual", "Estado actual (Zona 1; Zona 2; Zona 3; Zona 4)",
                           choices = ESTADOS, width = "100%"),
               selectInput("mes", "Mes", choices = setNames(seq_along(MESES), MESES), width = "100%"),
               actionButton("consultar", "Consultar decisión", icon = icon("magnifying-glass"), class = "accion"),
               div(class = "decision", tags$small("Recomendación"), textOutput("decision")))
        ),
        fluidRow(
          caja("Mapa de decisiones óptimas", "fire", width = 12,
               plotOutput("mapaDecisiones", height = 560),
               div(class = "ayuda", "Cada fila es uno de los 180 estados posibles de las cuatro zonas; cada columna, un mes."))
        )
      )
    )
  )
)

# ---------------------------------------------------------------------------
# Servidor
# ---------------------------------------------------------------------------
leerSegundaColumna <- function(archivo) {
  req(archivo)
  readxl::read_excel(archivo$datapath, sheet = 1, .name_repair = "unique_quiet")[[2]]
}

server <- function(input, output) {

  # ---- Fase I ----
  recuperacion <- reactive(leerSegundaColumna(input$archivoRecuperacion))
  distribuciones <- reactive(distribucionInfectados(ajustarExponencial(recuperacion())$estimate))
  # Los costos indirectos solo se aplican al oprimir "Guardar costos"
  indirectos <- eventReactive(input$guardarCostos, ignoreNULL = FALSE, {
    c(ambulatorio   = input$indAmbPac + input$indAmbCui,
      hospitalizado = input$indGraPac + input$indGraCui)
  })

  output$tablaCostosF1 <- renderDT(tabla(costoMensual(distribuciones(), indirectos())))

  graficoInfectados <- function(deps) {
    force(deps)
    renderPlotly({
      if (is.null(input$archivoRecuperacion)) return(vacio(MSJ_F1))
      colores <- PALETA[match(deps, DEPARTAMENTOS$departamento)]
      graficoLineas(distribuciones()[deps], "infectados", colores, area = length(deps) == 1) |>
        estilo(NULL, "Número de personas infectadas", "Probabilidad")
    })
  }
  for (d in DEPARTAMENTOS$departamento) output[[paste0("infectados", d)]] <- graficoInfectados(d)
  output$infectadosTodos <- graficoInfectados(DEPARTAMENTOS$departamento)

  # ---- Fase II: vectores ----
  saneamiento <- reactive(leerSegundaColumna(input$archivoSaneamiento))
  ajusteSan <- reactive(ajustarExponencial(saneamiento()))
  municipios <- reactive(analizarMunicipios(ajusteSan()$estimate, input$equipos))
  sensibilidad <- reactive(sensibilidadEquipos(ajusteSan()$estimate))

  output$pvalor <- renderText({
    p <- round(fitdistrplus::gofstat(ajusteSan())$chisqpvalue, 2)
    if (p < 0.05) "Los datos ingresados no cumplen el ajuste exponencial (p-value < 0,05). Revíselos e ingréselos nuevamente."
    else paste("p-value =", p)
  })
  output$tablaDescriptivas <- renderDT(tabla(estadisticasDescriptivas(saneamiento())))
  output$tablaMunicipios <- renderDT(tabla(tablaMunicipios(municipios())))

  output$graficoReservorios <- renderPlotly({
    if (is.null(input$archivoSaneamiento)) return(vacio(MSJ_F2))
    graficoLineas(lapply(municipios(), `[[`, "estable"), "reservorios") |>
      estilo(NULL, "Reservorios infectados", "Probabilidad en estado estable")
  })

  output$graficoSensibilidad <- renderPlotly({
    if (is.null(input$archivoSaneamiento)) return(vacio(MSJ_F2))
    ind <- INDICADORES_F2[[input$indicador]]
    s <- sensibilidad()
    series <- split(s[[input$indicador]], s$municipio)[names(MUNICIPIOS)]
    graficoLineas(series, "equipos", x = sort(unique(s$equipos)), modo = "lines+markers", yhover = ind$hover) |>
      estilo(ind$titulo, "Número de equipos de saneamiento", ind$eje, ind$formato) |>
      layout(xaxis = list(dtick = 1), hovermode = "x unified")
  })

  # ---- Fase II: etapas ----
  output$tablaEtapas <- renderDT(tabla(resumenEtapas))
  output$graficoConvalecencia <- renderPlotly({
    plot_ly(sensEtapas, x = ~proba, y = ~costo, type = "scatter", mode = "lines",
            line = list(color = PALETA[1], width = 3), fill = "tozeroy", fillcolor = "#0F766E1A",
            hovertemplate = "P = %{x:.3f}<br>Costo: $%{y:,.0f}<extra></extra>") |>
      estilo(NULL, "Probabilidad", "Costo (COP)", "$,.0f")
  })

  # ---- Fase III ----
  output$casosEsperados <- renderPlotly({
    plot_ly(type = "indicator", mode = "number", value = politica$valor[input$estadoInicial, 1],
            number = list(valueformat = ",.0f", font = list(size = 56, color = "#0F766E")),
            title = list(text = "Total esperado de nuevos casos de dengue<br><span style='font-size:12px;color:#64748B'>siguiendo la política óptima desde el estado elegido</span>",
                         font = list(size = 14, color = "#0B1F33"))) |>
      layout(paper_bgcolor = "rgba(0,0,0,0)", margin = list(t = 60, b = 10),
             font = list(family = "Inter, system-ui, sans-serif")) |>
      config(displayModeBar = FALSE)
  })

  decision <- eventReactive(input$consultar, {
    DECISIONES[politica$decision[input$estadoActual, as.integer(input$mes)]]
  })
  output$decision <- renderText(if (input$consultar == 0) "Elija un estado y un mes" else decision())

  output$mapaDecisiones <- renderPlot(mapaDecisiones(politica$decision), res = 110)
}

shinyApp(ui, server)
