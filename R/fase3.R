# Fase III · Política óptima de intervención (programación dinámica estocástica).
# Estado: nivel de infección de cada una de las 4 zonas. Cada mes se decide
# qué zona intervenir (o ninguna) para minimizar los nuevos casos esperados en
# 12 meses. La infección del mes siguiente en cada zona es triangular, con moda
# proporcional al nivel actual y a la precipitación del mes.

NIVELES_ZONA <- list(
  c("0-25", "25-50", "50-75", "75-100", "100-125"),
  c("0-25", "25-50", "50-75"),
  c("0-25", "25-50", "50-75", "75-100", "100-125", "125-150"),
  c("0-25", "25-50")
)
MAX_INFECTADOS <- c(125, 75, 150, 50)
PRECIPITACION  <- c(99, 79, 76, 96, 68, 59, 44, 71, 98, 112, 135, 136)  # mm por mes
CASOS_POR_INFECTADO <- 35
MESES <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio",
           "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")
DECISIONES <- c("No hacer nada", paste("Intervenir la zona", 1:4))

# Índice del nivel de cada zona en cada estado y nombre del estado ("0-25;25-50;...")
INDICE_ESTADOS <- as.matrix(expand.grid(lapply(NIVELES_ZONA, seq_along)))
ESTADOS <- apply(expand.grid(NIVELES_ZONA), 1, paste, collapse = ";")

# Límites inferior y superior de cada nivel de la zona z ("25-50" -> 25, 50)
limitesZona <- function(z) do.call(rbind, lapply(strsplit(NIVELES_ZONA[[z]], "-"), as.numeric))

# Matriz nivel -> nivel de una zona en un mes
transicionZona <- function(z, mes) {
  lim <- limitesZona(z)
  medio <- rowMeans(lim)
  b <- MAX_INFECTADOS[z]
  t(vapply(medio, function(m) {
    moda <- min(b, m * PRECIPITACION[mes] / 100)
    triangle::ptriangle(lim[, 2], 0, b, moda) - triangle::ptriangle(lim[, 1], 0, b, moda)
  }, numeric(nrow(lim))))
}

politicaOptima <- function() {
  nE <- length(ESTADOS)
  nMeses <- length(PRECIPITACION)
  medio <- sapply(seq_along(NIVELES_ZONA), function(z) rowMeans(limitesZona(z))[INDICE_ESTADOS[, z]])
  costo <- CASOS_POR_INFECTADO * rowSums(medio)   # igual para todas las decisiones

  valor    <- matrix(0, nE, nMeses, dimnames = list(ESTADOS, MESES))
  decision <- matrix(0L, nE, nMeses, dimnames = list(ESTADOS, MESES))
  valor[, nMeses] <- costo
  decision[, nMeses] <- 1L

  # Destinos con la zona z en el nivel más bajo (zona intervenida)
  limpia <- lapply(1:4, function(z) matrix(INDICE_ESTADOS[, z] == 1, nE, nE, byrow = TRUE))

  for (t in (nMeses - 1):1) {
    Pz <- lapply(1:4, function(z) {
      i <- INDICE_ESTADOS[, z]
      transicionZona(z, t)[i, i, drop = FALSE]
    })
    P <- c(list(Reduce(`*`, Pz)),
           lapply(1:4, function(z) limpia[[z]] * Reduce(`*`, Pz[-z])))
    futuro <- vapply(P, function(Pd) as.numeric(Pd %*% valor[, t + 1]), numeric(nE))
    total  <- costo + futuro
    valor[, t]    <- apply(total, 1, min)
    decision[, t] <- apply(total, 1, which.min)
  }
  list(valor = valor, decision = decision)
}
