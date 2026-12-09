library(shiny)
library(shinydashboard)
library(fitdistrplus)
library(readxl)
library(plotly)
library(DT)
library(scales)
library(reshape2)
library(ggplot2)

source("Fase 2D.R")
source("Fase 1.R")
source("Fase 3.R")

#Cálculos fijos (no dependen de lo que cargue el usuario): se hacen una sola vez
#al iniciar la app y quedan compartidos entre todas las sesiones
invisible(matrizClinica())
invisible(recursemos())
invisible(resultadosF3())

# ------------------------------------------------------------------
# Estilo visual
# ------------------------------------------------------------------
paleta <- c("#0F766E", "#F59E0B", "#6366F1", "#E11D48")
colDecision <- c("No hacer nada" = "#CBD5E1", "Intervenir Z1" = "#0F766E",
                 "Intervenir Z2" = "#F59E0B", "Intervenir Z3" = "#6366F1",
                 "Intervenir Z4" = "#E11D48")

#Aplica el mismo estilo a todas las gráficas plotly
estilo <- function(p, titulo = NULL, xt = NULL, yt = NULL, yformato = NULL) {
  p %>%
    layout(
      title = list(text = titulo, x = 0.01, xanchor = "left",
                   font = list(size = 15, color = "#0B1F33")),
      font = list(family = "Inter, system-ui, sans-serif", color = "#334155", size = 12),
      xaxis = list(title = xt, gridcolor = "#EEF2F6", zeroline = FALSE),
      yaxis = list(title = yt, gridcolor = "#EEF2F6", zeroline = FALSE, tickformat = yformato),
      legend = list(orientation = "h", x = 0, y = -0.3, yanchor = "top"),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      margin = list(t = if (is.null(titulo)) 20 else 50, l = 60, r = 20, b = 20),
      hoverlabel = list(bgcolor = "#0B1F33", font = list(color = "white"))
    ) %>%
    config(displaylogo = FALSE,
           modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines"))
}

#Tablas limpias, sin buscador ni paginación
tabla <- function(df) {
  if (is.null(df)) return(NULL)
  datatable(df, class = "compact hover", selection = "none",
            options = list(dom = "t", ordering = FALSE, paging = FALSE))
}

#Mensaje cuando aún no hay datos cargados
vacio <- function(texto) {
  plotly_empty(type = "scatter", mode = "markers") %>%
    layout(annotations = list(text = texto, showarrow = FALSE,
                              font = list(size = 14, color = "#94A3B8")),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>%
    config(displayModeBar = FALSE)
}

css <- "
@import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap');
body, .content-wrapper, .main-sidebar, h1, h2, h3, h4, .main-header .logo {
  font-family: 'Inter', system-ui, -apple-system, 'Segoe UI', sans-serif !important; }
.content-wrapper, .right-side { background: #F4F7FA; }
.content { padding: 22px 26px; }

/* Encabezado y barra lateral */
.skin-blue .main-header .logo, .skin-blue .main-header .logo:hover { background: #0B1F33; font-weight: 700; font-size: 17px; letter-spacing: .2px; }
.skin-blue .main-header .logo .fa, .skin-blue .main-header .logo svg { color: #2DD4BF; }
.skin-blue .main-header .navbar { background: #0B1F33; }
.skin-blue .main-header .navbar .sidebar-toggle:hover { background: #12304D; }
.skin-blue .main-sidebar, .skin-blue .left-side { background: #0E2740; }
.skin-blue .sidebar-menu > li > a { color: #B6C6D6; border-left: 3px solid transparent; padding: 13px 15px; }
.skin-blue .sidebar-menu > li.active > a, .skin-blue .sidebar-menu > li > a:hover {
  background: #12304D; color: #fff; border-left-color: #2DD4BF; }
.skin-blue .sidebar-menu > li > .treeview-menu { background: #0B1F33; }
.skin-blue .treeview-menu > li > a { color: #9FB3C8; padding: 9px 5px 9px 22px; }
.skin-blue .treeview-menu > li.active > a, .skin-blue .treeview-menu > li > a:hover { color: #2DD4BF; }
.sidebar-nota { color: #7D93AA; font-size: 12px; padding: 4px 18px 0; line-height: 1.5; }
.main-sidebar hr { border-color: #1C3A57; margin: 12px 15px; }

/* Encabezado de cada sección */
.encabezado { margin: 0 0 18px; }
.encabezado h2 { margin: 0; font-size: 24px; font-weight: 700; color: #0B1F33; }
.encabezado p { margin: 6px 0 0; color: #64748B; font-size: 14px; max-width: 900px; }
.etiqueta { display: inline-block; background: #CCFBF1; color: #0F766E; font-weight: 600;
  font-size: 11px; letter-spacing: .6px; text-transform: uppercase; padding: 3px 9px; border-radius: 999px; margin-bottom: 8px; }

/* Tarjetas */
.box, .nav-tabs-custom { border: none !important; border-radius: 14px; background: #fff;
  box-shadow: 0 1px 2px rgba(15,23,42,.06), 0 6px 18px rgba(15,23,42,.05); }
.box.box-solid.box-primary > .box-header, .box-header { background: transparent; color: #0B1F33; border-bottom: 1px solid #EEF2F6; padding: 14px 18px; }
.box-header .box-title { font-size: 15px; font-weight: 600; }
.box-header > .fa, .box-header > .fas { color: #0F766E; }
.box-body { padding: 16px 18px; }
.box .btn-box-tool { color: #94A3B8; }
.nav-tabs-custom > .nav-tabs { border-bottom: 1px solid #EEF2F6; }
.nav-tabs-custom > .nav-tabs > li.header { font-size: 15px; font-weight: 600; color: #0B1F33; padding-left: 18px; }
.nav-tabs-custom > .nav-tabs > li > a { color: #64748B; font-weight: 500; }
.nav-tabs-custom > .nav-tabs > li.active { border-top-color: #0F766E; }
.nav-tabs-custom > .nav-tabs > li.active > a { color: #0F766E; }

/* Controles */
.form-control, .selectize-input { border-radius: 9px !important; border-color: #DCE3EA !important; box-shadow: none !important; }
.form-control:focus, .selectize-input.focus { border-color: #2DD4BF !important; }
label, .control-label { font-weight: 500; color: #334155; font-size: 13px; }
.btn-primary, .btn-default.accion { background: #0F766E; border: none; color: #fff; border-radius: 9px;
  padding: 8px 16px; font-weight: 600; }
.btn-primary:hover, .btn-default.accion:hover { background: #115E59; color: #fff; }
.btn-file { background: #0F766E; color: #fff; border: none; border-radius: 9px 0 0 9px !important; }
.progress-bar { background: #0F766E; }
.irs--shiny .irs-bar, .irs--shiny .irs-single { background: #0F766E; border-color: #0F766E; }
.irs--shiny .irs-handle { border-color: #0F766E; }
input[type=checkbox], input[type=radio] { accent-color: #0F766E; }
.radio label, .checkbox label { font-weight: 400; }
.pvalor pre { background: #F1F5F9; border: none; border-radius: 9px; color: #0B1F33; white-space: pre-wrap; }

/* Tablas */
table.dataTable { border-collapse: collapse !important; }
table.dataTable thead th { color: #64748B; font-weight: 600; font-size: 12px; border-bottom: 1px solid #E2E8F0 !important; }
table.dataTable tbody td { border-top: 1px solid #F1F5F9 !important; font-variant-numeric: tabular-nums; }
table.dataTable tbody tr:hover { background: #F8FAFC !important; }

/* Resultado de la decisión óptima */
.decision { margin-top: 16px; padding: 18px; border-radius: 12px; background: linear-gradient(135deg,#0F766E,#0E7490);
  color: #fff; min-height: 64px; }
.decision small { display: block; opacity: .8; font-size: 12px; text-transform: uppercase; letter-spacing: .6px; }
.decision .shiny-text-output { font-size: 22px; font-weight: 700; }
.ayuda { color: #94A3B8; font-size: 12px; margin-top: 6px; }
"

encabezado <- function(etiqueta, titulo, texto) {
  div(class = "encabezado", span(class = "etiqueta", etiqueta), h2(titulo), p(texto))
}

# ------------------------------------------------------------------
# Interfaz de usuario
# ------------------------------------------------------------------
ui <- dashboardPage(
  skin = "blue", title = "El Dengue en Colombia",
  dashboardHeader(title = span(icon("virus"), " El Dengue en Colombia"), titleWidth = 280),
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      menuItem("Fase I · Costos de atención", tabName = "faseI", icon = icon("bed-pulse")),
      menuItem("Fase II", icon = icon("truck-medical"), startExpanded = TRUE,
               menuSubItem("Propagación de vectores", tabName = "vectores", icon = icon("bug")),
               menuSubItem("Etapas clínicas", tabName = "etapas", icon = icon("heart-pulse"))),
      menuItem("Fase III · Política óptima", tabName = "faseIII", icon = icon("route"))
    ),
    hr(),
    div(class = "sidebar-nota", icon("circle-info"),
        " Cargue los archivos de Excel en las fases I y II para ver los resultados.")
  ),
  dashboardBody(
    tags$head(tags$style(HTML(css))),
    tabItems(

      # ---------------- Fase I ----------------
      tabItem(
        tabName = "faseI",
        encabezado("Fase I", "Costos de atención por departamento",
                   "Cadenas de Markov en tiempo continuo para el número de personas infectadas en Meta, Tolima, Huila y Santander, y el costo mensual promedio de atenderlas en el largo plazo."),
        fluidRow(
          box(title = tagList(icon("file-arrow-up"), "Datos de recuperación"), width = 4, collapsible = TRUE,
              fileInput("ArchivoFase1", "Archivo de tiempos de recuperación (.xlsx)", accept = ".xlsx",
                        buttonLabel = "Buscar…", placeholder = "Ningún archivo")),
          box(title = tagList(icon("money-bill-wave"), "Costos indirectos del tratamiento"), width = 8, collapsible = TRUE,
              fluidRow(
                column(6,
                       numericInput("indAmbPac", "Paciente ambulatorio ($)", value = 391300, step = 1000),
                       numericInput("indGraPac", "Paciente hospitalizado ($)", value = 680050, step = 1000)),
                column(6,
                       numericInput("indAmbCui", "Cuidador ambulatorio ($)", value = 298550, step = 1000),
                       numericInput("indGraCui", "Cuidador hospitalizado ($)", value = 406700, step = 1000))
              ),
              actionButton("guardar", "Guardar costos", icon = icon("floppy-disk"), class = "accion"))
        ),
        fluidRow(
          box(title = tagList(icon("table"), "Costo mensual promedio"), width = 4, collapsible = TRUE,
              dataTableOutput("costosF1")),
          tabBox(width = 8, title = "Personas infectadas en el largo plazo", id = "tabset2",
                 side = "right", selected = "Meta",
                 tabPanel("Todos", plotlyOutput("grafoLoco5", height = 380)),
                 tabPanel("Santander", plotlyOutput("grafoLoco4", height = 380)),
                 tabPanel("Huila", plotlyOutput("grafoLoco3", height = 380)),
                 tabPanel("Tolima", plotlyOutput("grafoLoco2", height = 380)),
                 tabPanel("Meta", plotlyOutput("grafoLoco1", height = 380)))
        )
      ),

      # ---------------- Fase II: vectores ----------------
      tabItem(
        tabName = "vectores",
        encabezado("Fase II", "Propagación de vectores",
                   "Reservorios infectados en Barbosa, Lebrija, Rionegro y Socorro según el número de equipos de saneamiento asignados a cada municipio."),
        fluidRow(
          box(title = tagList(icon("sliders"), "Controles"), width = 5, collapsible = TRUE,
              fileInput("ArchivoEntrada", "Archivo de información de saneamiento (.xlsx)", accept = ".xlsx",
                        buttonLabel = "Buscar…", placeholder = "Ningún archivo"),
              sliderInput("EquiSan", "Equipos sanitarios por municipio", min = 1, max = 18, value = 10, width = "100%"),
              checkboxInput("show", "Mostrar p-value del ajuste exponencial", value = FALSE),
              conditionalPanel("input.show", div(class = "pvalor", verbatimTextOutput("pvalue")))),
          box(title = tagList(icon("chart-simple"), "Estadísticas descriptivas"), width = 7, collapsible = TRUE,
              dataTableOutput("estadDesc"))
        ),
        fluidRow(
          tabBox(width = 12, title = "Análisis de datos", id = "tabset1", side = "right",
                 selected = "Análisis municipios",
                 tabPanel("Distribución en el largo plazo", plotlyOutput("grafo", height = 400)),
                 tabPanel("Análisis municipios", dataTableOutput("tiempitos")))
        ),
        fluidRow(
          box(title = tagList(icon("bullseye"), "Análisis de sensibilidad"), width = 4, collapsible = TRUE,
              radioButtons("radio", "Indicador a visualizar",
                           choiceNames = c("Reservorios infectados en el largo plazo",
                                           "Días para decretar la primera emergencia",
                                           "Costos de limpieza mensuales en el largo plazo"),
                           choiceValues = c(1, 2, 3))),
          box(title = tagList(icon("chart-line"), "Sensibilidad al número de equipos"), width = 8, collapsible = TRUE,
              plotlyOutput("mauroEstaChill", height = 360))
        )
      ),

      # ---------------- Fase II: etapas ----------------
      tabItem(
        tabName = "etapas",
        encabezado("Fase II", "Etapas clínicas del dengue",
                   "Cadena de Markov absorbente construida con el historial médico de los pacientes: tiempo con síntomas y costo del tratamiento."),
        fluidRow(
          box(title = tagList(icon("table"), "Resultados"), width = 5, collapsible = TRUE,
              dataTableOutput("datosDiscreta")),
          box(title = tagList(icon("chart-line"), "Costo total vs. probabilidad de que un convaleciente supere la enfermedad"), width = 7, collapsible = TRUE,
              plotlyOutput("grafoSensible", height = 340))
        )
      ),

      # ---------------- Fase III ----------------
      tabItem(
        tabName = "faseIII",
        encabezado("Fase III", "Política óptima de intervención",
                   "Programación dinámica estocástica sobre 12 meses: en cada mes y estado de las cuatro zonas se elige qué zona intervenir para minimizar los nuevos casos."),
        fluidRow(
          box(title = tagList(icon("map-location-dot"), "Casos esperados según el estado inicial"), width = 6, collapsible = TRUE,
              selectInput("esInicial", "Estado inicial (Zona 1; Zona 2; Zona 3; Zona 4)",
                          choices = estadosLocos(), selected = estadosLocos()[180], width = "100%"),
              plotlyOutput("losDoodles", height = 220)),
          box(title = tagList(icon("wand-magic-sparkles"), "Decisión óptima"), width = 6, collapsible = TRUE,
              selectInput("esActual", "Estado actual (Zona 1; Zona 2; Zona 3; Zona 4)",
                          choices = estadosLocos(), width = "100%"),
              selectInput("mes", "Mes", width = "100%",
                          choices = setNames(1:12, c("Enero","Febrero","Marzo","Abril","Mayo","Junio","Julio",
                                                     "Agosto","Septiembre","Octubre","Noviembre","Diciembre"))),
              actionButton("consultar", "Consultar decisión", icon = icon("magnifying-glass"), class = "accion"),
              div(class = "decision", tags$small("Recomendación"), textOutput("queHago")))
        ),
        fluidRow(
          box(title = tagList(icon("fire"), "Mapa de decisiones óptimas"), width = 12, collapsible = TRUE,
              plotOutput("acabamos", height = 560),
              div(class = "ayuda", "Cada fila es uno de los 180 estados posibles de las cuatro zonas; cada columna, un mes."))
        )
      )
    )
  )
)

# ------------------------------------------------------------------
# Lógica del servidor
# ------------------------------------------------------------------
server <- function(input, output) {

  #Funciones reactivas
  datosSaneamiento <- eventReactive(input$ArchivoEntrada, {
    Archivo1 <- input$ArchivoEntrada
    if (is.null(Archivo1)) return(NULL)
    read_excel(Archivo1$datapath, sheet = 1, col_names = TRUE)[[2]]
  })

  tiemposRecuperacion <- eventReactive(input$ArchivoFase1, {
    Archivo2 <- input$ArchivoFase1
    if (is.null(Archivo2)) return(NULL)
    read_excel(Archivo2$datapath, sheet = 1, col_names = TRUE)[[2]]
  })

  pruebaBondadAjuste <- eventReactive(datosSaneamiento(), pruebaBondad(datosSaneamiento()))
  pruebaBondadRecup  <- eventReactive(tiemposRecuperacion(), pruebaBondadF1(tiemposRecuperacion()))
  estadisticas       <- eventReactive(datosSaneamiento(), estadisticasDezcr(datosSaneamiento()))

  cadenasMarkov <- eventReactive(list(pruebaBondadAjuste(), input$EquiSan), {
    if (is.null(datosSaneamiento())) return(NULL)
    crearCadenas(pruebaBondadAjuste()$estimate, input$EquiSan)
  })

  cadenasMarkovF1 <- eventReactive(pruebaBondadRecup(), {
    if (is.null(tiemposRecuperacion())) return(NULL)
    crearCadenasF1(pruebaBondadRecup()$estimate)
  })

  costosRecuperacion <- eventReactive(list(cadenasMarkovF1(), input$guardar), {
    analizarCostos(cadenasMarkovF1(), input$indAmbPac + input$indAmbCui, input$indGraPac + input$indGraCui)
  })

  datosEsperado <- eventReactive(cadenasMarkovF1(), analizarEsperado(cadenasMarkovF1()))
  valoresTiempos <- eventReactive(cadenasMarkov(), analizarTiempos(cadenasMarkov(), input$EquiSan))
  distProbab <- eventReactive(cadenasMarkov(), probabilidades(cadenasMarkov()))
  sensF2 <- eventReactive(datosSaneamiento(), analizarSensF2(pruebaBondadAjuste()$estimate))

  vPol <- eventReactive(input$esInicial, ayudita(input$esInicial))
  dOpt <- eventReactive(input$consultar, ayuda(input$esActual, input$mes))

  #Valores que no dependen del usuario
  tablaDiscreta <- cadenaDiscreta()
  datosSensibles <- mauroEstaSensible()

  # ---------------- Fase I ----------------
  output$costosF1 <- renderDataTable({
    if (is.null(tiemposRecuperacion())) return(NULL)
    tabla(costosRecuperacion())
  })

  grafoDepartamento <- function(i, nombre, color) {
    renderPlotly({
      if (is.null(input$ArchivoFase1)) return(vacio("Cargue el archivo de tiempos de recuperación"))
      p <- datosEsperado()[[i]]
      plot_ly(x = seq_along(p) - 1, y = p, type = "scatter", mode = "lines",
              fill = "tozeroy", line = list(color = color, width = 2),
              fillcolor = paste0(color, "33"), name = nombre,
              hovertemplate = "%{x} infectados<br>P = %{y:.4f}<extra></extra>") %>%
        estilo(NULL,
               "Número de personas infectadas", "Probabilidad")
    })
  }
  output$grafoLoco1 <- grafoDepartamento(1, "Meta", paleta[1])
  output$grafoLoco2 <- grafoDepartamento(3, "Tolima", paleta[2])
  output$grafoLoco3 <- grafoDepartamento(2, "Huila", paleta[3])
  output$grafoLoco4 <- grafoDepartamento(4, "Santander", paleta[4])

  output$grafoLoco5 <- renderPlotly({
    if (is.null(input$ArchivoFase1)) return(vacio("Cargue el archivo de tiempos de recuperación"))
    d <- datosEsperado()
    nombres <- c("Meta", "Huila", "Tolima", "Santander")
    colores <- paleta[c(1, 3, 2, 4)]
    p <- plot_ly()
    for (i in 1:4) {
      p <- add_trace(p, x = seq_along(d[[i]]) - 1, y = d[[i]], type = "scatter", mode = "lines",
                     name = nombres[i], line = list(color = colores[i], width = 2),
                     hovertemplate = paste0(nombres[i], ": %{x} infectados<br>P = %{y:.4f}<extra></extra>"))
    }
    estilo(p, NULL,
           "Número de personas infectadas", "Probabilidad")
  })

  # ---------------- Fase II: vectores ----------------
  output$pvalue <- renderText({
    pvalue <- round(gofstat(pruebaBondadAjuste())$chisqpvalue, 2)
    if (pvalue < 0.05) {
      return("Los datos ingresados no cumplen el ajuste exponencial (p-value < 0,05). Revíselos e ingréselos nuevamente.")
    }
    paste("p-value =", pvalue)
  })

  output$estadDesc <- renderDataTable({
    if (is.null(datosSaneamiento())) return(NULL)
    tabla(estadisticas())
  })

  output$tiempitos <- renderDataTable({
    if (is.null(datosSaneamiento())) return(NULL)
    tabla(valoresTiempos())
  })

  output$grafo <- renderPlotly({
    if (is.null(input$ArchivoEntrada)) return(vacio("Cargue el archivo de información de saneamiento"))
    v <- distProbab()
    nombres <- c("Barbosa", "Lebrija", "Rionegro", "Socorro")
    p <- plot_ly()
    for (i in 1:4) {
      p <- add_trace(p, x = seq_along(v[[i]]) - 1, y = v[[i]], type = "scatter", mode = "lines",
                     name = nombres[i], line = list(color = paleta[i], width = 2),
                     hovertemplate = paste0(nombres[i], ": %{x} reservorios<br>P = %{y:.4f}<extra></extra>"))
    }
    estilo(p, NULL,
           "Reservorios infectados", "Probabilidad en estado estable")
  })

  output$mauroEstaChill <- renderPlotly({
    if (is.null(input$ArchivoEntrada)) return(vacio("Cargue el archivo de información de saneamiento"))
    l <- sensF2()
    #Orden de la lista: Barbosa, Lebrija, Socorro, Rionegro (1-8); costos: Barbosa, Lebrija, Rionegro, Socorro (9-12)
    series <- switch(as.character(input$radio),
      "1" = list(y = l[c(1, 2, 4, 3)], t = "Reservorios infectados en el largo plazo", yt = "Reservorios infectados", f = ",.1f"),
      "2" = list(y = l[c(5, 6, 8, 7)], t = "Días para decretar la primera emergencia", yt = "Tiempo (días)", f = ",.2f"),
      "3" = list(y = l[c(9, 10, 11, 12)], t = "Costos de limpieza mensuales en el largo plazo", yt = "Costo (COP)", f = "$,.0f"))
    nombres <- c("Barbosa", "Lebrija", "Rionegro", "Socorro")
    p <- plot_ly()
    for (i in 1:4) {
      p <- add_trace(p, x = l[[13]], y = series$y[[i]], type = "scatter", mode = "lines+markers",
                     name = nombres[i], line = list(color = paleta[i], width = 2),
                     marker = list(color = paleta[i], size = 7))
    }
    estilo(p, series$t, "Número de equipos de saneamiento", series$yt, series$f) %>%
      layout(xaxis = list(dtick = 1), hovermode = "x unified")
  })

  # ---------------- Fase II: etapas ----------------
  output$datosDiscreta <- renderDataTable(tabla(tablaDiscreta))

  output$grafoSensible <- renderPlotly({
    d <- datosSensibles
    plot_ly(d, x = ~probas, y = ~costosTotales, type = "scatter", mode = "lines",
            line = list(color = paleta[1], width = 3), fill = "tozeroy", fillcolor = "#0F766E1A",
            hovertemplate = "P = %{x:.3f}<br>Costo: $%{y:,.0f}<extra></extra>") %>%
      estilo(NULL,
             "Probabilidad", "Costo (COP)", "$,.0f")
  })

  # ---------------- Fase III ----------------
  output$losDoodles <- renderPlotly({
    plot_ly(type = "indicator", mode = "number", value = as.numeric(vPol()),
            number = list(valueformat = ",.0f", font = list(size = 56, color = "#0F766E")),
            title = list(text = "Total esperado de nuevos casos de dengue<br><span style='font-size:12px;color:#64748B'>siguiendo la política óptima desde el estado elegido</span>",
                         font = list(size = 14, color = "#0B1F33"))) %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", margin = list(t = 60, b = 10),
             font = list(family = "Inter, system-ui, sans-serif")) %>%
      config(displayModeBar = FALSE)
  })

  output$queHago <- renderText({
    if (input$consultar == 0) return("Elija un estado y un mes")
    dOpt()
  })

  output$acabamos <- renderPlot({
    Mat_Dec <- recursemos()[[2]]
    d <- melt(Mat_Dec[seq_along(estadosLocos()), ])
    colnames(d) <- c("Estado", "Epoca", "Decision")
    d$Decision <- factor(names(colDecision)[d$Decision], levels = names(colDecision))
    ggplot(d, aes(x = Epoca, y = Estado, fill = Decision)) +
      geom_tile(show.legend = TRUE) +
      geom_vline(xintercept = seq(1.5, 11.5, 1), color = "white", linewidth = 0.6) +
      scale_fill_manual(values = colDecision, drop = FALSE, name = NULL) +
      scale_x_continuous(breaks = 1:12, expand = c(0, 0),
                         labels = c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Sep","Oct","Nov","Dic")) +
      labs(x = NULL, y = "Estado (180 combinaciones)") +
      theme_minimal(base_size = 13) +
      theme(axis.text.y = element_blank(), panel.grid = element_blank(),
            legend.position = "top", legend.justification = "left",
            axis.title.y = element_text(color = "#64748B"), axis.text.x = element_text(color = "#334155"),
            plot.background = element_rect(fill = "white", color = NA))
  }, res = 110)
}

# Run the application
shinyApp(ui = ui, server = server)
