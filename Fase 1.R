#Script desarrollo Fase 1-Proyecto Modelos Probabilísticos
#Versión optimizada: las cadenas son de nacimiento y muerte, así que la
#distribución de estado estable se calcula con su fórmula cerrada en lugar de
#construir matrices de 1500x1500 celda por celda y sacarles valores propios.

#Probabilidades de estado estable de una cadena de nacimiento y muerte
#lambda[k]: tasa de k-1 -> k ; mu[k]: tasa de k -> k-1 (k = 1..n-1)
estableNacMuerte <- function(lambda, mu){
  logPi <- c(0, cumsum(log(lambda) - log(mu)))
  pi <- exp(logPi - max(logPi))
  return(pi / sum(pi))
}

pruebaBondadF1 <- function(tiempoRecuperacion){
  fit<- fitdist(tiempoRecuperacion, "exp")
  return(fit)
}

crearCadenasF1<- function(x){
  #Tasas de incidencia de la enfermedad en cada uno de los departamentos (casos/día)
  tasas <- c(Meta = 16.14318, Tolima = 12.27916, Huila = 15.70015, Santander = 27.99869)
  #Número máximo de infectados (espacio de estados 0..max)
  maximos <- c(Meta = 1353, Tolima = 981, Huila = 1137, Santander = 1500)

  #Tasa de recuperación/muerte de los enfermos (pacientes/día)
  tasaRecuperacion<-x

  #Probabilidades de estado estable de cada departamento
  estables <- lapply(names(tasas), function(d){
    n <- maximos[[d]]
    estableNacMuerte(lambda = rep(tasas[[d]], n), mu = (1:n) * tasaRecuperacion)
  })
  names(estables) <- names(tasas)
  return(estables)
}

analizarCostos <-function(x,y,z){
  #Valor esperado en estado estable
  esperados <- sapply(x, function(p) sum(p * (seq_along(p) - 1)))

  #Costos
  directoAmbulatorio<-16625+46550+103950
  directoGrave<-1437450+151900+184450
  costoAmbulatorio<-directoAmbulatorio+y
  costosGrave<-directoGrave+z

  #Costos en estado estable (5% grave, 95% ambulatorio)
  costosDep <- (30*esperados*0.05*costosGrave)+(30*esperados*0.95*costoAmbulatorio)

  calculos<-data.frame(dollar(round(costosDep[c("Meta","Tolima","Huila","Santander")],2)))
  rownames(calculos)<-c("Meta","Tolima","Huila","Santander")
  colnames(calculos)<-c("Costo mensual promedio")
  return(calculos)
}

analizarEsperado<-function(x){
  #Mismo orden que la versión original: Meta, Huila, Tolima, Santander
  return(list(x$Meta, x$Huila, x$Tolima, x$Santander))
}
