library(triangle)
#Versión optimizada: la recursión usa matrices de transición precalculadas
#(sin strsplit ni ptriangle dentro de cinco for anidados), su resultado se
#guarda en memoria, y Resultados.xlsx se lee una sola vez.

.nivelesZonas <- list(
  c("0-25","25-50","50-75","75-100","100-125"),
  c("0-25","25-50","50-75"),
  c("0-25","25-50","50-75","75-100","100-125","125-150"),
  c("0-25","25-50")
)

.estadosFinal <- local({
  estados<-expand.grid(.nivelesZonas[[1]],.nivelesZonas[[2]],.nivelesZonas[[3]],.nivelesZonas[[4]])
  apply(estados,1,paste,collapse=";")
})

estadosLocos<-function(){
  return(.estadosFinal)
}

.cacheF3 <- new.env()

recursemos<-function(){
  if (!is.null(.cacheF3$res)) return(.cacheF3$res)

  TMax<-12
  maxInfectados<-c(125,75,150,50)
  decisiones<-c(1, 2, 3, 4, 5)
  nE <- length(.estadosFinal)

  #Índice del nivel de cada zona en cada estado (mismo orden de expand.grid)
  idx <- as.matrix(expand.grid(lapply(.nivelesZonas, seq_along)))
  #Límites y punto medio de cada nivel
  lim <- lapply(.nivelesZonas, function(v) do.call(rbind, lapply(strsplit(v,"-"), as.numeric)))
  medio <- lapply(lim, rowSums)
  medio <- lapply(medio, `/`, 2)

  #Retornos (iguales para todas las decisiones)
  medEstado <- sapply(1:4, function(z) medio[[z]][idx[,z]])
  retornos <- matrix(35*rowSums(medEstado), nE, length(decisiones))
  rownames(retornos) <- .estadosFinal

  precipitacion<-c(99, 79, 76, 96, 68, 59, 44, 71, 98, 112, 135, 136)

  Ft <- matrix(0,nrow=nE,ncol=TMax)
  Mat_Dec<-matrix(0,nrow=nE,ncol=TMax)
  rownames(Ft)<-.estadosFinal
  rownames(Mat_Dec)<-.estadosFinal

  Ft[,TMax]<-apply(retornos,1,min)
  Mat_Dec[,TMax]<-apply(retornos,1,which.min)

  for(t in (TMax-1):1){
    #Probabilidad por zona: nivel de origen (fila) -> nivel de destino (columna)
    pz <- lapply(1:4, function(z){
      L <- lim[[z]]
      sapply(seq_len(nrow(L)), function(d) sapply(seq_len(nrow(L)), function(o){
        moda <- min(maxInfectados[z], medio[[z]][o]*(precipitacion[t]/100))
        ptriangle(q=L[d,2],a=0,b=maxInfectados[z],c=moda)-ptriangle(q=L[d,1],a=0,b=maxInfectados[z],c=moda)
      }))
    })
    #Matriz estado -> estado de cada zona
    Pz <- lapply(1:4, function(z) pz[[z]][idx[,z], idx[,z], drop=FALSE])
    #Destino con la zona z en "0-25" (zona intervenida)
    limpia <- lapply(1:4, function(z) matrix(idx[,z]==1, nE, nE, byrow=TRUE))

    P <- list(
      Pz[[1]]*Pz[[2]]*Pz[[3]]*Pz[[4]],          #No hacer nada
      limpia[[1]]*Pz[[2]]*Pz[[3]]*Pz[[4]],      #Intervenir Z1
      limpia[[2]]*Pz[[1]]*Pz[[3]]*Pz[[4]],      #Intervenir Z2
      limpia[[3]]*Pz[[1]]*Pz[[2]]*Pz[[4]],      #Intervenir Z3
      limpia[[4]]*Pz[[1]]*Pz[[2]]*Pz[[3]]       #Intervenir Z4
    )
    Aux <- sapply(1:5, function(j) retornos[,j] + as.numeric(P[[j]] %*% Ft[,t+1]))

    Ft[,t] <- apply(Aux, 1, min)
    Mat_Dec[,t] <- decisiones[apply(Aux, 1, which.min)]
  }

  .cacheF3$res <- list(Ft, Mat_Dec)
  return(.cacheF3$res)
}

#Resultados.xlsx se lee una sola vez
resultadosF3 <- function(){
  if (is.null(.cacheF3$Mat_Dec)) {
    .cacheF3$Mat_Dec <- read_excel("Resultados.xlsx", sheet = "Mat_Dec")
    .cacheF3$Ft <- read_excel("Resultados.xlsx", sheet = "Ft")
  }
  return(.cacheF3)
}

ayuda<-function(x,y){
  Mat_Dec <- resultadosF3()$Mat_Dec
  y<-as.numeric(y)
  i <- match(x, .estadosFinal)
  decisionOpt <- as.numeric(Mat_Dec[[y+1]][i])

  respuestas <- c("No hacer nada","Intervenir la zona 1","Intervenir la zona 2","Intervenir la zona 3","Intervenir la zona 4")
  return(respuestas[decisionOpt])
}

ayudita<-function(x){
  Ft <- resultadosF3()$Ft
  i <- match(x, .estadosFinal)
  return(as.numeric(Ft[[2]][i]))
}
