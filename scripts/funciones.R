###############################################################################
# funciones.R — constantes y funciones usadas por todos los scripts
# (se carga con source() al inicio de cada script; no ejecuta análisis)
###############################################################################

library(here)
library(sp)

# ---------------------------------------------------------------------------
# Constantes (se definen una sola vez)
# ---------------------------------------------------------------------------
RUTA_PUNTOS   <- here("data", "raw", "puntos_aleat.csv")
RUTA_NDVI     <- here("data", "raw", "lc_ndvi_base.tif")
RUTA_CLASES   <- here("data", "raw", "lc_ndvi_clases.tif")
RUTA_LIMITE   <- here("data", "raw", "shapes", "limite_utm19s.shp")
RUTA_DRENAJES <- here("data", "raw", "shapes", "drenajes_pnlc.shp")
RUTA_VALIDOS  <- here("data", "processed", "puntos_validados.csv")

CUTOFF      <- 8500                 # extensión: ~2/3 de la distancia máxima entre puntos (12.554 m)
WIDTH       <- 850                  # grano: 1/10 de la extensión
DIRECCIONES <- c(0, 45, 90, 135)    # azimut desde el norte (0 = N-S, 90 = E-O)
CLASES      <- c(2, 5)              # clases de NDVI analizadas (no se traslapan)
TOLERANCIA  <- 30                   # m (1 píxel de NDVI) para puntos en el borde del parque

# Modelos de variograma de la elevación ajustados a mano (valores iniciales)
MODELOS_ELEV <- list(
  "Todos"   = gstat::vgm(psill = 147000, model = "Sph", range = 9000, nugget = 0),
  "Clase 2" = gstat::vgm(psill = 166000, model = "Gau", range = 4200, nugget = 7800),
  "Clase 5" = gstat::vgm(psill = 41000,  model = "Sph", range = 4800, nugget = 100)
)
# Modelos del NDVI a escala fina (extensión 2.000 m; grano 200 m)
MODELOS_NDVI <- list(
  "Clase 2" = gstat::vgm(psill = 0.00123, model = "Sph", range = 530, nugget = 0.00011),
  "Clase 5" = gstat::vgm(psill = 0.00041, model = "Sph", range = 420, nugget = 0.00046)
)

COLORES   <- c("Todos" = "#257de0", "Clase 2" = "#f47230", "Clase 5" = "#00b894")
ETQ_DIR   <- c("0" = "0° (N–S)", "45" = "45° (NE–SO)", "90" = "90° (E–O)", "135" = "135° (NO–SE)")
COLOR_DIR <- setNames(c("#257de0", "#f47230", "#00b894", "#f2a600"), ETQ_DIR)
FUENTE    <- "Arial"

# ---------------------------------------------------------------------------
# Datos
# ---------------------------------------------------------------------------

#' Valida la tabla de puntos y devuelve los datos válidos + un reporte.
#' Reglas (cada una es una fila del reporte):
#'   1. existen las columnas esperadas
#'   2. no hay identificadores (fid) repetidos ni coordenadas duplicadas
#'   3. NDVI entre -1 y 1 (rango físico del índice)
#'   4. clase de NDVI entera entre 1 y 5
#'   5. las clases no se traslapan en NDVI (cada clase es un intervalo distinto)
#'   6. elevación entre 0 y 2.300 m (rango plausible para el parque)
#'   7. los puntos caen dentro del límite del parque (tolerancia de 30 m = 1 píxel)
#'   8. faltantes (NA): se informan y las filas se eliminan
validar_puntos <- function(datos, limite) {
  esperadas <- c("fid", "X", "Y", "LC_NDVI_cl", "LC_NDVI_ba", "elev")
  faltan <- setdiff(esperadas, names(datos))
  if (length(faltan) > 0) stop("Faltan columnas: ", paste(faltan, collapse = ", "))  # error crítico

  completos <- complete.cases(datos[, esperadas])
  d <- datos[completos, ]

  pts_sf  <- sf::st_as_sf(d, coords = c("X", "Y"), crs = sf::st_crs(limite))
  dentro  <- lengths(sf::st_is_within_distance(pts_sf, sf::st_union(limite), dist = TOLERANCIA)) > 0
  rangos  <- aggregate(LC_NDVI_ba ~ LC_NDVI_cl, data = d, FUN = range)
  rangos  <- rangos[order(rangos$LC_NDVI_cl), ]
  sin_traslape <- all(head(rangos$LC_NDVI_ba[, 2], -1) < tail(rangos$LC_NDVI_ba[, 1], -1))

  reporte <- data.frame(
    regla = c("Columnas esperadas", "fid únicos", "Coordenadas no duplicadas", "NDVI en [-1, 1]",
              "Clase entera 1-5", "Clases sin traslape de NDVI", "Elevación en [0, 2300] m",
              "Puntos dentro del parque (± 30 m)", "Filas con NA (eliminadas)"),
    cumple = c(TRUE, !anyDuplicated(d$fid), !anyDuplicated(d[, c("X", "Y")]),
               all(d$LC_NDVI_ba >= -1 & d$LC_NDVI_ba <= 1),
               all(d$LC_NDVI_cl %in% 1:5), sin_traslape,
               all(d$elev >= 0 & d$elev <= 2300), all(dentro), sum(!completos) == 0),
    detalle = c("", sum(duplicated(d$fid)), sum(duplicated(d[, c("X", "Y")])),
                sum(d$LC_NDVI_ba < -1 | d$LC_NDVI_ba > 1), sum(!d$LC_NDVI_cl %in% 1:5), "",
                sum(d$elev < 0 | d$elev > 2300), sum(!dentro), sum(!completos))
  )
  list(datos = d[dentro, ], reporte = reporte)
}

#' Lee los puntos ya validados (data/processed). Si no existen, avisa.
leer_validados <- function() {
  if (!file.exists(RUTA_VALIDOS)) stop("Primero ejecute scripts/01_validacion.R")
  read.csv(RUTA_VALIDOS)
}

#' Devuelve la lista con los tres conjuntos: Todos, Clase 2 y Clase 5.
definir_conjuntos <- function(d) {
  c(list("Todos" = d),
    setNames(lapply(CLASES, function(k) subset(d, LC_NDVI_cl == k)), paste("Clase", CLASES)))
}

#' Convierte cada conjunto en objeto espacial (SpatialPointsDataFrame) para gstat.
a_espacial <- function(conj) lapply(conj, function(d) { sp::coordinates(d) <- c("X", "Y"); d })

# ---------------------------------------------------------------------------
# Variogramas
# ---------------------------------------------------------------------------

#' Ajusta el modelo (valores iniciales a mano) y calcula r y RMSE
#' en las MISMAS distancias del variograma experimental.
ajustar_modelo <- function(v, modelo_inicial) {
  f   <- gstat::fit.variogram(v, modelo_inicial)
  est <- gstat::variogramLine(f, dist_vector = v$dist)$gamma
  tipo <- as.character(f$model[2])
  factor_rp <- c(Sph = 1, Exp = 3, Gau = sqrt(3))[tipo]   # rango práctico
  list(modelo = f,
       parametros = data.frame(modelo = tipo, nugget = f$psill[1], meseta = sum(f$psill),
                               rango = f$range[2], rango_practico = f$range[2] * factor_rp,
                               nugget_meseta_pct = 100 * f$psill[1] / sum(f$psill),
                               r = cor(v$gamma, est), RMSE = Metrics::rmse(v$gamma, est)))
}

#' Variogramas simples y cruzado NDVI–elevación (objeto gstat con dos variables).
variograma_cruzado <- function(d, alpha = NULL) {
  g <- gstat::gstat(NULL, "NDVI", LC_NDVI_ba ~ 1, d)
  g <- gstat::gstat(g, "elev", elev ~ 1, d)
  if (is.null(alpha)) gstat::variogram(g, cutoff = CUTOFF, width = WIDTH)
  else gstat::variogram(g, cutoff = CUTOFF, width = WIDTH, alpha = alpha)
}

#' Coeficiente de codispersión: rho(h) = gamma_cruzado / raiz(gamma_NDVI * gamma_elev)
codispersion <- function(vv) data.frame(
  dist = vv$dist[vv$id == "NDVI.elev"],
  cruz = vv$gamma[vv$id == "NDVI.elev"],
  rho  = vv$gamma[vv$id == "NDVI.elev"] / sqrt(vv$gamma[vv$id == "NDVI"] * vv$gamma[vv$id == "elev"]))

#' Une una lista nombrada de data.frames en uno solo, con la columna "conjunto" ordenada.
apilar <- function(lista) {
  out <- do.call(rbind, lapply(names(lista), function(k) cbind(conjunto = k, lista[[k]])))
  out$conjunto <- factor(out$conjunto, levels = names(lista))
  out
}

# ---------------------------------------------------------------------------
# Figuras
# ---------------------------------------------------------------------------
tema_taller <- function() {
  ggplot2::theme_minimal(base_size = 9, base_family = FUENTE) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold", hjust = 0),
                   legend.position = "bottom")
}

guardar_figura <- function(plot, archivo, alto_cm) {
  ggplot2::ggsave(here("figures", archivo), plot, width = 18, height = alto_cm,
                  units = "cm", dpi = 300, bg = "white")
}

guardar_tabla <- function(tabla, archivo) write.csv(tabla, here("output", archivo), row.names = FALSE)
