# Fase I · Personas infectadas y costo de atención por departamento.
# Cada departamento es una cola M/M/inf truncada: llegan casos a tasa constante
# y cada enfermo se recupera (o muere) a la tasa estimada con los datos.

DEPARTAMENTOS <- data.frame(
  departamento = c("Meta", "Tolima", "Huila", "Santander"),
  incidencia   = c(16.14318, 12.27916, 15.70015, 27.99869),  # casos / día
  maximo       = c(1353, 981, 1137, 1500)                    # tope de infectados
)

# Costos directos por paciente (COP)
COSTO_DIRECTO <- c(ambulatorio = 16625 + 46550 + 103950,
                   hospitalizado = 1437450 + 151900 + 184450)
PROPORCION_GRAVES <- 0.05

# Lista con la distribución de estado estable de cada departamento
distribucionInfectados <- function(tasaRecuperacion) {
  with(DEPARTAMENTOS, setNames(
    Map(function(l, n) estableNacMuerte(rep(l, n), seq_len(n) * tasaRecuperacion),
        incidencia, maximo),
    departamento))
}

# Costo mensual promedio de atención en el largo plazo.
# indirecto: costos indirectos (paciente + cuidador) de cada tipo de caso
costoMensual <- function(distribuciones, indirecto) {
  esperados <- vapply(distribuciones, valorEsperado, numeric(1))
  costo <- COSTO_DIRECTO + indirecto[names(COSTO_DIRECTO)]
  mensual <- 30 * esperados * PROPORCION_GRAVES * costo[["hospitalizado"]] +
             30 * esperados * (1 - PROPORCION_GRAVES) * costo[["ambulatorio"]]
  data.frame(`Costo mensual promedio` = scales::dollar(round(mensual, 2)),
             row.names = names(mensual), check.names = FALSE)
}
