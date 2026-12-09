#Script desarrollo Fase 2-Proyecto Modelos Probabilísticos
#Versión optimizada: matrices Q armadas de forma vectorizada (sin doble for),
#estado estable con la fórmula cerrada de nacimiento y muerte, y el archivo
#ABS.xlsm se lee una sola vez.

#Probabilidades de estado estable de una cadena de nacimiento y muerte
estableNacMuerte <- function(lambda, mu){
  logPi <- c(0, cumsum(log(lambda) - log(mu)))
  pi <- exp(logPi - max(logPi))
  return(pi / sum(pi))
}

#Tiempo esperado para subir del estado (i-1) al estado (j-1), i < j
#(lo mismo que markovchain::ExpectedTime(C, i, j), con la fórmula cerrada de
#nacimiento y muerte: E = sum_k [sum_{l<=k} pi_l] / (pi_k * lambda_k))
tiempoEsperado <- function(lambda, mu, i, j){
  logPi <- c(0, cumsum(log(lambda) - log(mu)))
  k <- i:(j - 1)
  sum(sapply(k, function(kk) sum(exp(logPi[1:kk] - logPi[kk])) / lambda[kk]))
}

#Datos de los cuatro municipios (orden: Barbosa, Lebrija, Rionegro, Socorro)
municipiosF2 <- list(
  Barbosa  = list(tasa = 0.1775642, N = 288),
  Lebrija  = list(tasa = 0.3007228, N = 396),
  Rionegro = list(tasa = 0.2106036, N = 260),
  Socorro  = list(tasa = 0.1990426, N = 308)
)

#Calcula, para un municipio, el estado estable, tiempo a la primera emergencia,
#esperado estable y costo de limpieza
analizarMunicipio <- function(m, mu, nEquipos){
  i <- 1:m$N
  lambda <- m$tasa * (m$N - (i - 1))
  muVec <- pmin(i, nEquipos) * mu
  p <- estableNacMuerte(lambda, muVec)
  estados <- 0:m$N
  list(
    estable = p,
    tiempo = tiempoEsperado(lambda, muVec, 1, 0.25 * m$N + 1),
    esperado = sum(p * estados),
    costo = (12500*24*30) * sum(pmin(estados, nEquipos) * p)
  )
}

pruebaBondad <- function(tiempoSaneamiento){
  fit<- fitdist(tiempoSaneamiento, "exp")
  return(fit)
}

crearCadenas<-function(x, y){
  mu<-x*24
  lapply(municipiosF2, analizarMunicipio, mu = mu, nEquipos = y)
}

estadisticasDezcr<-function(x){
  datos<-as.vector(x)

  resSum<-c()
  resSum[1]<-round(min(datos),4)
  resSum[2]<-round(quantile(datos,0.25),3)
  resSum[3]<-round(quantile(datos,0.5),3)
  resSum[4]<-round(mean(datos),3)
  resSum[5]<-round(quantile(datos,0.75),3)
  resSum[6]<-round(max(datos),3)
  valor<-resSum

  estadDesc<-data.frame(valor)
  rownames(estadDesc)<-c("Min.","Primer cuartil","Mediana","Media","Tercer cuartil","Max.")
  colnames(estadDesc)<-c("Valor")

  return(estadDesc)
}

analizarTiempos<-function(z,x){
  calculos<-data.frame(
    round(sapply(z, `[[`, "esperado"), 3),
    round(sapply(z, `[[`, "tiempo"), 3),
    dollar(round(sapply(z, `[[`, "costo"), 2))
  )
  colnames(calculos)<-c("Numero de reservorios infectados en largo plazo","Dias para decretar primera emergencia sanitaria","Costos de limpieza mensuales en el largo plazo")
  rownames(calculos)<-c("Barbosa","Lebrija","Rionegro","Socorro")
  return(calculos)
}

analizarSensF2 <-function(x){
  mu<-x*24
  res <- lapply(1:11, function(n) lapply(municipiosF2, analizarMunicipio, mu = mu, nEquipos = n))
  serie <- function(mun, campo) sapply(res, function(r) r[[mun]][[campo]])

  #Mismo orden de la lista que la versión original
  respuesta <- list(
    serie("Barbosa","esperado"), serie("Lebrija","esperado"), serie("Socorro","esperado"), serie("Rionegro","esperado"),
    serie("Barbosa","tiempo"),   serie("Lebrija","tiempo"),   serie("Socorro","tiempo"),   serie("Rionegro","tiempo"),
    serie("Barbosa","costo"),    serie("Lebrija","costo"),    serie("Rionegro","costo"),   serie("Socorro","costo"),
    1:11
  )
  return(respuesta)
}

probabilidades <- function(z){
  return(list(z$Barbosa$estable, z$Lebrija$estable, z$Rionegro$estable, z$Socorro$estable))
}

#---------------- Cadena discreta (etapas clínicas) ----------------
#ABS.xlsm pesa ~8 MB: se lee y se procesa una única vez y se guarda en memoria
.cacheABS <- new.env()

matrizClinica <- function(){
  if (is.null(.cacheABS$matrizP)) {
    HistorialMedico <- read_excel("ABS.xlsm", sheet = "Cosas locas definitivas")
    estados <- read_excel("ABS.xlsm", sheet = "Hoja1")
    est<-estados$Estados

    ids <- HistorialMedico$`ID del paciente`
    edo <- HistorialMedico$`Estado del paciente`
    #Ordenar por paciente conservando el orden de las filas de cada uno
    o <- order(match(ids, unique(ids)), seq_along(ids))
    ids <- ids[o]; edo <- edo[o]
    k <- which(ids[-1] == ids[-length(ids)])
    matrizP <- unclass(table(factor(edo[k], levels = est), factor(edo[k + 1], levels = est)))
    matrizP <- matrix(as.numeric(matrizP), length(est), length(est), dimnames = list(est, est))

    absorbente<-"FD"
    matrizP[absorbente,absorbente]=1
    matrizP<-matrizP/rowSums(matrizP)

    .cacheABS$matrizP <- matrizP
    .cacheABS$transitorios <- est[which(!est %in% absorbente)]
  }
  return(.cacheABS)
}

costoCadena <- function(matrizP, transitorios){
  Q<-matrizP[transitorios,transitorios]
  B<-solve(diag(length(transitorios))-Q)
  t2<-matrix(B[2,3:8])
  costos<-c(50000,100000,120000,700000,600000,500000)
  list(costosPersona = t(t2)%*%costos, padeciendo = colSums(t2))
}

cadenaDiscreta <- function(){
  m <- matrizClinica()
  r <- costoCadena(m$matrizP, m$transitorios)
  costosTotales<-round(r$costosPersona*582.37,0)

  respuesta<-c()
  respuesta[1]<-dollar(r$costosPersona)
  respuesta[2]<-dollar(costosTotales)
  respuesta[3]<-r$padeciendo

  respuesta<-data.frame(respuesta)
  colnames(respuesta)<-c("Valores")
  rownames(respuesta)<-c("Costo por persona por tratamiento de la enfermedad", "Costo total por tratamiento de la enfermedad", "Tiempo promedio que una persona padece los sintomas de la enfermedad")
  return(respuesta)
}

mauroEstaSensible <- function(){
  probas<-seq(0.01,1,by=0.002)
  m <- matrizClinica()
  matrizP <- m$matrizP
  costosTotales <- sapply(probas, function(i){
    matrizP["ECO","S"]=i
    matrizP["ECO","ECO"]=1-i
    as.numeric(costoCadena(matrizP, m$transitorios)$costosPersona)*582.37
  })
  data<-data.frame(probas,costosTotales)
  return(data)
}
