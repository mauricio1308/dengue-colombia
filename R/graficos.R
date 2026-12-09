# Componentes visuales compartidos por las cuatro secciones de la app.

PALETA <- c("#0F766E", "#F59E0B", "#6366F1", "#E11D48")
COLOR_DECISION <- setNames(c("#CBD5E1", "#0F766E", "#F59E0B", "#6366F1", "#E11D48"),
                           c("No hacer nada", paste0("Intervenir Z", 1:4)))

# Mismo estilo para todas las gráficas plotly
estilo <- function(p, titulo = NULL, xt = NULL, yt = NULL, yformato = NULL) {
  p |>
    plotly::layout(
      title = list(text = titulo, x = 0.01, xanchor = "left",
                   font = list(size = 15, color = "#0B1F33")),
      font = list(family = "Inter, system-ui, sans-serif", color = "#334155", size = 12),
      xaxis = list(title = xt, gridcolor = "#EEF2F6", zeroline = FALSE),
      yaxis = list(title = yt, gridcolor = "#EEF2F6", zeroline = FALSE, tickformat = yformato),
      legend = list(orientation = "h", x = 0, y = -0.3, yanchor = "top"),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      margin = list(t = if (is.null(titulo)) 20 else 50, l = 60, r = 20, b = 20),
      hoverlabel = list(bgcolor = "#0B1F33", font = list(color = "white"))
    ) |>
    plotly::config(displaylogo = FALSE,
                   modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines"))
}

# Una línea por elemento de `series` (lista con nombres); el eje x es 0, 1, 2, ...
# salvo que se dé `x`. `unidad` y `yhover` arman el texto al pasar el cursor.
graficoLineas <- function(series, unidad, colores = PALETA, x = NULL, area = FALSE,
                          modo = "lines", yhover = "P = %{y:.4f}") {
  p <- plotly::plot_ly()
  for (i in seq_along(series)) {
    y <- series[[i]]
    nombre <- names(series)[i]
    p <- plotly::add_trace(
      p, x = if (is.null(x)) seq_along(y) - 1 else x, y = y,
      type = "scatter", mode = modo, name = nombre,
      line = list(color = colores[i], width = 2),
      marker = if (modo != "lines") list(color = colores[i], size = 7),
      fill = if (area) "tozeroy", fillcolor = if (area) paste0(colores[i], "33"),
      hovertemplate = paste0(nombre, ": %{x} ", unidad, "<br>", yhover, "<extra></extra>"))
  }
  p
}

# Tabla limpia, sin buscador ni paginación
tabla <- function(df) {
  DT::datatable(df, class = "compact hover", selection = "none",
                options = list(dom = "t", ordering = FALSE, paging = FALSE))
}

# Gráfica vacía con un mensaje mientras no haya datos
vacio <- function(texto) {
  plotly::plotly_empty(type = "scatter", mode = "markers") |>
    plotly::layout(annotations = list(text = texto, showarrow = FALSE,
                                      font = list(size = 14, color = "#94A3B8")),
                   paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
    plotly::config(displayModeBar = FALSE)
}

encabezado <- function(etiqueta, titulo, texto) {
  shiny::div(class = "encabezado", shiny::span(class = "etiqueta", etiqueta),
             shiny::h2(titulo), shiny::p(texto))
}

# Caja con ícono en el título y colapsable
caja <- function(titulo, icono, ..., width = 6) {
  shinydashboard::box(title = shiny::tagList(shiny::icon(icono), titulo),
                      width = width, collapsible = TRUE, ...)
}

# Mapa de calor estado x mes con la decisión óptima
mapaDecisiones <- function(decision) {
  d <- data.frame(Estado   = factor(rownames(decision), levels = rownames(decision)),
                  Mes      = rep(seq_len(ncol(decision)), each = nrow(decision)),
                  Decision = factor(names(COLOR_DECISION)[decision], levels = names(COLOR_DECISION)))
  ggplot2::ggplot(d, ggplot2::aes(Mes, Estado, fill = Decision)) +
    ggplot2::geom_tile() +
    ggplot2::geom_vline(xintercept = seq(1.5, 11.5, 1), color = "white", linewidth = 0.6) +
    ggplot2::scale_fill_manual(values = COLOR_DECISION, drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(breaks = 1:12, labels = substr(MESES, 1, 3), expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = paste0("Estado (", nrow(decision), " combinaciones)")) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
                   legend.position = "top", legend.justification = "left",
                   axis.title.y = ggplot2::element_text(color = "#64748B"),
                   axis.text.x = ggplot2::element_text(color = "#334155"),
                   plot.background = ggplot2::element_rect(fill = "white", color = NA))
}
