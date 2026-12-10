###############################################################################
# 00_validacion.R — valida los puntos (árboles) del Taller 2 antes del análisis
# Entrada : data/raw/puntos_arboles.xlsx, data/raw/shapes/area_estudio.shp
# Salida  : data/processed/puntos_arboles_validados.csv, output/validacion.csv
# Los datos crudos no se modifican. Solo se eliminan filas con NA en las
# variables usadas; las demás reglas se informan.
###############################################################################

library(here); library(readxl); library(sf)

crudos <- as.data.frame(read_excel(here("data", "raw", "puntos_arboles.xlsx")))
area   <- st_read(here("data", "raw", "shapes", "area_estudio.shp"), quiet = TRUE)

esperadas <- c("x", "y", "Sentinel_N", "Landsat8_N", "Pendiente", "MDT")
faltan <- setdiff(esperadas, names(crudos))
if (length(faltan) > 0) stop("Faltan columnas: ", paste(faltan, collapse = ", "))  # error crítico

completos <- complete.cases(crudos[, esperadas])
d <- crudos[completos, ]
pts <- st_as_sf(d, coords = c("x", "y"), crs = 32719)
dentro <- lengths(st_is_within_distance(pts, st_union(st_transform(area, 32719)), dist = 10)) > 0

reporte <- data.frame(
  regla = c("Columnas esperadas", "Columnas numéricas", "Coordenadas no duplicadas",
            "NDVI Sentinel-2 en [-1, 1]", "NDVI Landsat 8 en [-1, 1]", "Pendiente en [0, 200] %",
            "Elevación (MDT) en [500, 3500] m", "Puntos dentro de la ladera (± 10 m)",
            "Filas con NA (eliminadas)"),
  cumple = c(TRUE, all(sapply(d[, esperadas], is.numeric)), !anyDuplicated(d[, c("x", "y")]),
             all(abs(d$Sentinel_N) <= 1), all(abs(d$Landsat8_N) <= 1),
             all(d$Pendiente >= 0 & d$Pendiente <= 200), all(d$MDT >= 500 & d$MDT <= 3500),
             all(dentro), sum(!completos) == 0),
  detalle = c("", "", sum(duplicated(d[, c("x", "y")])),
              paste(round(range(d$Sentinel_N), 3), collapse = " a "),
              paste(round(range(d$Landsat8_N), 3), collapse = " a "),
              paste(round(range(d$Pendiente), 1), collapse = " a "),
              paste(round(range(d$MDT)), collapse = " a "), sum(!dentro), sum(!completos))
)
print(reporte)
cat("Árboles crudos:", nrow(crudos), "| válidos:", nrow(d), "\n")

dir.create(here("data", "processed"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("output"), showWarnings = FALSE)
write.csv(d, here("data", "processed", "puntos_arboles_validados.csv"), row.names = FALSE)
write.csv(reporte, here("output", "validacion.csv"), row.names = FALSE)
