###############################################################################
# 00_validacion.R — valida los datos crudos del Taller 1 antes del análisis
# Entrada : data/raw (imágenes Sentinel-2 y Landsat 8; capas de la cuenca)
# Salida  : output/validacion.csv
# Los datos crudos no se modifican. Las geometrías inválidas de la vegetación
# se corrigen dentro de los scripts 01-03 (st_make_valid).
###############################################################################

library(here); library(terra); library(sf)

raw <- function(...) here("data", "raw", ...)
archivos <- c(raw("sentinel2_10m.tif"), raw("landsat8_30m.tif"),
              raw("shapes", c("cuenca_aguas_de_ramon.shp", "drenajes_aguas_de_ramon.shp",
                              "veg_arborea_aguas_de_ramon.shp")))
faltan <- archivos[!file.exists(archivos)]
if (length(faltan) > 0) stop("Faltan archivos: ", paste(basename(faltan), collapse = ", "))  # error crítico

s2  <- rast(raw("sentinel2_10m.tif"))
l8  <- rast(raw("landsat8_30m.tif"))[[1:7]]   # B1-B7 (B10-B11 son térmicas, no reflectancia)
cue <- st_read(raw("shapes", "cuenca_aguas_de_ramon.shp"), quiet = TRUE)
veg <- st_read(raw("shapes", "veg_arborea_aguas_de_ramon.shp"), quiet = TRUE)

rango <- function(r) range(minmax(setMinMax(r)), na.rm = TRUE)
na_pct <- function(r) round(100 * mean(is.na(values(r[[1]]))), 1)

r_s2 <- rango(s2); r_l8 <- rango(l8)
inval <- sum(!st_is_valid(veg))
dentro <- relate(ext(s2), ext(vect(cue)), "covers") && relate(ext(l8), ext(vect(cue)), "covers")

reporte <- data.frame(
  regla = c("Archivos presentes", "Mismo sistema de coordenadas (EPSG:32719) en imágenes y capas",
            "Resolución Sentinel-2 = 10 m", "Resolución Landsat 8 = 30 m",
            "Sentinel-2 con 12 bandas", "Reflectancia Sentinel-2 en [0, 1]",
            "Reflectancia Landsat 8 (B1-B7) en [0, 1]", "Las imágenes cubren la cuenca",
            "Campo ID_ESP1 en la vegetación", "Geometrías válidas en la vegetación",
            "% de NA en la banda 1 (S2 / L8)"),
  cumple = c(TRUE,
             crs(s2, describe = TRUE)$code == "32719" && same.crs(s2, l8) && same.crs(s2, vect(cue)) && same.crs(s2, vect(veg)),
             all(res(s2) == 10), all(res(l8) == 30), nlyr(s2) == 12,
             r_s2[1] >= 0 && r_s2[2] <= 1, r_l8[1] >= 0 && r_l8[2] <= 1, dentro,
             "ID_ESP1" %in% names(veg), inval == 0, NA),
  detalle = c("", paste0("EPSG:", crs(s2, describe = TRUE)$code),
              paste(res(s2), collapse = " x "), paste(res(l8), collapse = " x "), nlyr(s2),
              paste(round(r_s2, 3), collapse = " a "), paste(round(r_l8, 3), collapse = " a "), "",
              paste(names(table(veg$ID_ESP1)), table(veg$ID_ESP1), sep = "=", collapse = "; "),
              paste(inval, "inválidas (se corrigen en los scripts)"),
              paste(na_pct(s2), "/", na_pct(l8)))
)
print(reporte)
dir.create(here("output"), showWarnings = FALSE)
write.csv(reporte, here("output", "validacion.csv"), row.names = FALSE)
