# Herramientas para cadenas de nacimiento y muerte (CMTC con estados 0..n).
# lambda[k]: tasa de k-1 -> k ; mu[k]: tasa de k -> k-1, para k = 1..n.
# Se usan las fórmulas cerradas en vez de armar la matriz generadora completa.

# Distribución de estado estable: pi_k ∝ prod_{i<=k} lambda_i / mu_i
# (en escala logarítmica para no desbordar con más de mil estados)
estableNacMuerte <- function(lambda, mu) {
  logPi <- c(0, cumsum(log(lambda) - log(mu)))
  pi <- exp(logPi - max(logPi))
  pi / sum(pi)
}

# Tiempo esperado para subir del estado `desde` al estado `hasta` (desde < hasta).
# Equivale a markovchain::ExpectedTime() sobre la misma cadena:
#   E = sum_{k=desde}^{hasta-1} [sum_{l<=k} pi_l] / (pi_k * lambda_{k+1})
tiempoEsperado <- function(lambda, mu, desde, hasta) {
  logPi <- c(0, cumsum(log(lambda) - log(mu)))
  sum(vapply((desde + 1):hasta, function(k) {
    sum(exp(logPi[1:k] - logPi[k])) / lambda[k]
  }, numeric(1)))
}

valorEsperado <- function(p) sum(p * (seq_along(p) - 1))

ajustarExponencial <- function(x) fitdistrplus::fitdist(x, "exp")
