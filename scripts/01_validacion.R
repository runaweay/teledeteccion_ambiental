###############################################################################
# 01_validacion.R — valida los datos crudos y guarda los datos procesados
# Entrada : data/raw/puntos_aleat.csv, data/raw/shapes/Limite_UTM19s.shp
# Salida  : data/processed/puntos_validados.csv, output/validacion.csv
###############################################################################

source(here::here("scripts", "funciones.R"))

crudos <- read.csv(RUTA_PUNTOS, sep = ";", fileEncoding = "UTF-8-BOM")   # los datos crudos no se modifican
limite <- sf::st_read(RUTA_LIMITE, quiet = TRUE)

val <- validar_puntos(crudos, limite)
print(val$reporte)

dir.create(here("data", "processed"), showWarnings = FALSE, recursive = TRUE)
write.csv(val$datos, RUTA_VALIDOS, row.names = FALSE)
guardar_tabla(val$reporte, "validacion.csv")

cat("Puntos crudos:", nrow(crudos), "| puntos válidos:", nrow(val$datos), "\n")
