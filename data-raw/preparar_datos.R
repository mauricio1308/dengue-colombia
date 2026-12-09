# Prepara los datos que usa la app a partir de los archivos originales.
# Se corre una sola vez desde la raíz del repo:  Rscript data-raw/preparar_datos.R
#
# ABS.xlsm (~8 MB, 71 mil registros) contiene el historial diario de cada paciente.
# La app solo necesita cuántas veces se pasa de una etapa clínica a otra,
# así que se guarda esa tabla de conteos de 9x9 en data/transiciones_clinicas.csv.

library(readxl)

historial <- read_excel("data-raw/ABS.xlsm", sheet = "Cosas locas definitivas")
etapas    <- read_excel("data-raw/ABS.xlsm", sheet = "Hoja1")$Estados

id    <- historial$`ID del paciente`
etapa <- historial$`Estado del paciente`

# Agrupar los registros por paciente, respetando el orden de las filas de cada uno
orden <- order(match(id, unique(id)), seq_along(id))
id    <- id[orden]
etapa <- etapa[orden]

# Pares (hoy, mañana) del mismo paciente
k <- which(id[-1] == id[-length(id)])
conteos <- table(desde = factor(etapa[k], levels = etapas),
                 hasta = factor(etapa[k + 1], levels = etapas))

write.csv(as.data.frame.matrix(conteos), "data/transiciones_clinicas.csv")
message("data/transiciones_clinicas.csv: ", sum(conteos), " transiciones entre ",
        length(etapas), " etapas")
