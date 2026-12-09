# Fase II · Propagación de vectores y etapas clínicas del dengue.

# ---------------------------------------------------------------------------
# Propagación de vectores: reservorios infectados en cada municipio
# ---------------------------------------------------------------------------
# Cada uno de los N reservorios sanos se infecta a `tasa` por día; los
# infectados se limpian con `equipos` equipos de saneamiento en paralelo.

MUNICIPIOS <- list(
  Barbosa  = list(tasa = 0.1775642, N = 288),
  Lebrija  = list(tasa = 0.3007228, N = 396),
  Rionegro = list(tasa = 0.2106036, N = 260),
  Socorro  = list(tasa = 0.1990426, N = 308)
)

COSTO_HORA_EQUIPO <- 12500        # COP
UMBRAL_EMERGENCIA <- 0.25         # fracción de reservorios infectados

analizarMunicipio <- function(m, mu, equipos) {
  i <- seq_len(m$N)
  lambda <- m$tasa * (m$N - (i - 1))
  muVec  <- pmin(i, equipos) * mu
  p <- estableNacMuerte(lambda, muVec)
  estados <- 0:m$N
  list(
    estable  = p,
    esperado = sum(p * estados),
    tiempo   = tiempoEsperado(lambda, muVec, 0, UMBRAL_EMERGENCIA * m$N),
    costo    = COSTO_HORA_EQUIPO * 24 * 30 * sum(pmin(estados, equipos) * p)
  )
}

# tasaSaneamiento: reservorios limpiados por hora por equipo (ajuste exponencial)
analizarMunicipios <- function(tasaSaneamiento, equipos) {
  lapply(MUNICIPIOS, analizarMunicipio, mu = tasaSaneamiento * 24, equipos = equipos)
}

tablaMunicipios <- function(res) {
  campo <- function(x) vapply(res, `[[`, numeric(1), x)
  data.frame(
    `Reservorios infectados en el largo plazo`        = round(campo("esperado"), 3),
    `Días para decretar la primera emergencia`        = round(campo("tiempo"), 3),
    `Costo mensual de limpieza en el largo plazo`     = scales::dollar(round(campo("costo"), 2)),
    check.names = FALSE)
}

# Indicadores de cada municipio para 1..11 equipos (formato largo)
sensibilidadEquipos <- function(tasaSaneamiento, equipos = 1:11) {
  do.call(rbind, lapply(equipos, function(n) {
    res <- analizarMunicipios(tasaSaneamiento, n)
    data.frame(equipos   = n,
               municipio = names(res),
               esperado  = vapply(res, `[[`, numeric(1), "esperado"),
               tiempo    = vapply(res, `[[`, numeric(1), "tiempo"),
               costo     = vapply(res, `[[`, numeric(1), "costo"),
               row.names = NULL)
  }))
}

estadisticasDescriptivas <- function(x) {
  data.frame(Valor = c(round(min(x), 4),
                       round(unname(quantile(x, c(0.25, 0.5))), 3),
                       round(mean(x), 3),
                       round(unname(quantile(x, 0.75)), 3),
                       round(max(x), 3)),
             row.names = c("Mín.", "Primer cuartil", "Mediana", "Media",
                           "Tercer cuartil", "Máx."))
}

# ---------------------------------------------------------------------------
# Etapas clínicas: cadena de Markov absorbente en tiempo discreto (días)
# ---------------------------------------------------------------------------
# Etapas (data-raw/ABS.xlsm, hoja "Hoja1"): S, I, EF, ECR, ECO (convalecencia),
# tres variantes de dengue grave (DG-CO, DG-HG, DG-EX) y FD, la única absorbente.

ETAPA_ABSORBENTE <- "FD"
COSTO_DIARIO <- c(EF = 50000, ECR = 100000, ECO = 120000,
                  `DG-CO` = 700000, `DG-HG` = 600000, `DG-EX` = 500000)
PACIENTES <- 582.37   # multiplicador del costo total usado en el informe de Fase II

# Matriz de transición estimada a partir de los conteos de data-raw/ABS.xlsm
matrizClinica <- function(archivo = "data/transiciones_clinicas.csv") {
  P <- as.matrix(read.csv(archivo, row.names = 1, check.names = FALSE))
  P[ETAPA_ABSORBENTE, ETAPA_ABSORBENTE] <- 1
  P / rowSums(P)
}

# Días esperados en cada etapa (para alguien recién infectado) y costo por persona
costoTratamiento <- function(P) {
  transitorias <- setdiff(rownames(P), ETAPA_ABSORBENTE)
  Q <- P[transitorias, transitorias]
  N <- solve(diag(length(transitorias)) - Q)   # matriz fundamental
  dias <- N["I", names(COSTO_DIARIO)]
  list(dias = dias, costoPersona = sum(dias * COSTO_DIARIO))
}

tablaEtapas <- function(P) {
  r <- costoTratamiento(P)
  data.frame(Valor = c(scales::dollar(r$costoPersona),
                       scales::dollar(round(r$costoPersona * PACIENTES)),
                       sum(r$dias)),
             row.names = c("Costo del tratamiento por persona",
                           "Costo total del tratamiento",
                           "Días promedio con síntomas"))
}

# Costo total según la probabilidad diaria de que un convaleciente se recupere
sensibilidadConvalecencia <- function(P, probas = seq(0.01, 1, by = 0.002)) {
  costo <- vapply(probas, function(p) {
    P["ECO", "S"] <- p
    P["ECO", "ECO"] <- 1 - p
    costoTratamiento(P)$costoPersona * PACIENTES
  }, numeric(1))
  data.frame(proba = probas, costo = costo)
}
