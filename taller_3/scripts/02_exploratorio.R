###############################################################################
# 02_exploratorio.R — estadística descriptiva, mapa y boxplots (Pregunta 1)
# Entrada : data/processed/puntos_validados.csv, rásteres y shapes de data/raw
# Salida  : output/tabla1_descriptiva.csv, figures/fig1_mapa.png, figures/fig2_boxplots.png
###############################################################################

source(here::here("scripts", "funciones.R"))
library(ggplot2); library(patchwork)

pts  <- leer_validados()
conj <- definir_conjuntos(pts)

# ---- Tabla 1 -----------------------------------------------------------------
asimetria <- function(x) mean((x - mean(x))^3) / sd(x)^3
tabla1 <- apilar(lapply(conj, function(d) do.call(rbind, lapply(c("elev", "LC_NDVI_ba"), function(v) {
  x <- d[[v]]
  data.frame(variable = v, n = length(x), media = mean(x), de = sd(x), cv = 100 * sd(x) / mean(x),
             min = min(x), mediana = median(x), max = max(x), asimetria = asimetria(x),
             shapiro_p = shapiro.test(x)$p.value)
}))))
guardar_tabla(tabla1, "tabla1_descriptiva.csv")
print(wilcox.test(conj[["Clase 2"]]$elev, conj[["Clase 5"]]$elev))   # ¿difiere la elevación entre clases?

# ---- Figura 1: mapa ----------------------------------------------------------
ndvi <- terra::rast(RUTA_NDVI);   names(ndvi) <- "NDVI"
cls  <- terra::rast(RUTA_CLASES); names(cls)  <- "clase"
lim  <- sf::st_read(RUTA_LIMITE, quiet = TRUE)
dren <- sf::st_transform(sf::st_read(RUTA_DRENAJES, quiet = TRUE), sf::st_crs(lim))

dn <- subset(terra::as.data.frame(ndvi, xy = TRUE, na.rm = TRUE), NDVI >= -1 & NDVI <= 1)
dc <- subset(terra::as.data.frame(cls,  xy = TRUE, na.rm = TRUE), clase %in% 1:5)

pts$grupo <- factor(ifelse(pts$LC_NDVI_cl %in% CLASES, paste("Clase", pts$LC_NDVI_cl), "Otras clases"),
                    levels = c(paste("Clase", CLASES), "Otras clases"))

base_mapa <- list(
  geom_sf(data = dren, colour = "#7fb3e6", linewidth = 0.2),
  geom_sf(data = lim, fill = NA, colour = "black", linewidth = 0.4),
  coord_sf(datum = sf::st_crs(lim)),
  scale_x_continuous(breaks = seq(300000, 312000, 4000)),
  labs(x = NULL, y = NULL), tema_taller(),
  theme(legend.position = "right", axis.text = element_text(size = 6)))

f1a <- ggplot() + geom_raster(data = dn, aes(x, y, fill = NDVI)) +
  scale_fill_distiller(palette = "YlGn", direction = 1, limits = c(0.1, 0.85), oob = scales::squish) +
  base_mapa + ggtitle("(a) NDVI")

f1b <- ggplot() + geom_raster(data = dc, aes(x, y, fill = factor(clase)), alpha = 0.55) +
  scale_fill_manual(name = "Clase NDVI", values = c("#f7fcb9", "#c2e699", "#78c679", "#31a354", "#006837")) +
  base_mapa +
  geom_point(data = pts, aes(X, Y, colour = grupo, shape = grupo, size = grupo)) +
  scale_colour_manual(name = "Puntos", values = c(unname(COLORES[paste("Clase", CLASES)]), "grey55")) +
  scale_shape_manual(name = "Puntos", values = c(16, 17, 20)) +
  scale_size_manual(name = "Puntos", values = c(1.1, 1.1, 0.5)) +
  ggtitle("(b) Clases de NDVI y puntos")

guardar_figura(f1a + f1b, "fig1_mapa.png", 9)

# ---- Figura 2: boxplots -------------------------------------------------------
largo <- apilar(lapply(conj, function(d) data.frame(elev = d$elev, NDVI = d$LC_NDVI_ba)))
caja <- function(var, ylab, titulo) ggplot(largo, aes(conjunto, .data[[var]], fill = conjunto)) +
  geom_boxplot(width = 0.5, alpha = 0.75, outlier.size = 0.6, outlier.colour = "grey50") +
  scale_fill_manual(values = COLORES, guide = "none") + labs(title = titulo, x = NULL, y = ylab) + tema_taller()
guardar_figura(caja("elev", "Elevación (m s.n.m.)", "(a) Elevación") + caja("NDVI", "NDVI", "(b) NDVI"),
               "fig2_boxplots.png", 7)
