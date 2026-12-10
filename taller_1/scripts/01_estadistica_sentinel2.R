## Opcional
rm(list = ls())           # Limpia el entorno
invisible(gc())           # Libera memoria
graphics.off()            # Cierra gráficos

###############################################################
# Visualización y estadísticas de base de imágenes satelitales 
###############################################################

## Instalación de paquetes
# install.packages(c("terra", "viridis", "gt", "ggplot2", "dplyr", "tidyr", "sf"))

## Cargar paquetes
library(terra)
# Paleta Okabe-Ito (apta para daltonismo) para colores categóricos
library(here)  # rutas relativas al proyecto (taller_1.Rproj); sin setwd()
library(viridis)
library(gt)
library(ggplot2)
library(dplyr)
library(tidyr)
library(sf)
library(patchwork) # Para combinar gráficos

## Directorio de trabajo
# Lectura de imagen satelital

############################################
## 1) Lectura y visualización de imágenes  
############################################
## Lectura de imagen satelital
img <- rast(here("data", "raw", "sentinel2_10m.tif"))      # Nombre del archivo según la imagen utilizada

structure(img)                    # Inspección de características

# Visualización RGB
par(mar = c(4, 4, 1, 1), oma = c(1.5, 1, 3, 1))
plotRGB(img, r = 4, g = 3, b = 2, stretch = "hist",
        axes = TRUE, maxcell = 5e5, asp = 1)
mtext("Imagen Sentinel-2 - Composición RGB (B4-B3-B2)", 
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)

# Lectura de archivos vectoriales
cuenca   <- vect(here("data", "raw", "shapes", "cuenca_aguas_de_ramon.shp"))                   # Límite de la cuenca
drenajes <- suppressWarnings(vect(here("data", "raw", "shapes", "drenajes_aguas_de_ramon.shp"))) # Drenajes
structure(cuenca)
structure(drenajes)

# Visualización de vectores
par(mar = c(5, 5, 5, 5), oma = c(0, 0, 2, 0))
plot(cuenca, axes = TRUE, lwd = 1, lty = 6, col = NA, border = "#D55E00", 
     main = "Cuenca Aguas de Ramón")
plot(drenajes, axes = FALSE, col = "#0072B2", add = TRUE)

# Leyenda de vectores
legend("bottomleft", inset = c(0.25, 0.02), xpd = NA,
       legend = c("Cuenca", "Drenajes"),
       col    = c("#D55E00", "#0072B2"),
       lty    = c(6, 1),
       lwd    = c(1, 2),
       bty    = "n",
       cex    = 0.6)

# Visualización RGB con vectores
par(mar = c(4, 4, 1, 1), oma = c(1.5, 1, 3, 1))
plotRGB(img, r = 4, g = 3, b = 2, stretch = "hist", 
        axes = TRUE, maxcell = 5e5, asp = 1)
plot(cuenca,   col = NA, border = "#D55E00",  lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(drenajes, col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.25, 0.02), xpd = NA,
       legend = c("Cuenca", "Drenajes"),
       col    = c("#D55E00", "#0072B2"),
       lty    = c(6, 1),
       lwd    = c(2, 1),
       bty    = "o", bg = "white",
       cex    = 0.6)
mtext("Cuenca Aguas de Ramón, Sentinel-2 RGB (B4-B3-B2)",
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)

# Visualización de una banda con vectores
par(mar = c(4, 4, 1, 1), oma = c(1.5, 1, 3, 1))
plot(img$B3, stretch = "hist", axes = TRUE)
plot(cuenca,   col = NA, border = "#D55E00",  lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(drenajes, col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.25, 0.02), xpd = NA,
       legend = c("Cuenca", "Drenajes"),
       col    = c("#D55E00", "#0072B2"),
       lty    = c(6, 1),
       lwd    = c(2, 1),
       bty    = "o", bg = "white",
       cex    = 0.6)
mtext("Cuenca Aguas de Ramón, Sentinel-2 Banda 3",
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)

############################################
## 2) Zoom y recortes
############################################

# Extensión de zoom
zoom <- ext(361693, 365581, 6299157, 6301018)

# Recortes
img_crop    <- crop(img, zoom)
cuenca_crop <- crop(cuenca, zoom)
dren_crop   <- crop(drenajes, zoom)

# Visualización RGB con vectores (zoom)
par(mar = c(4, 4, 1, 1), oma = c(1.5, 1, 3, 1))
plotRGB(img_crop, r = 4, g = 3, b = 2, stretch = "hist", 
        axes = TRUE, maxcell = 5e5, asp = 1)
plot(cuenca_crop, col = NA, border = "#D55E00", lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(dren_crop,  col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.01, 0.05), xpd = NA,
       legend = c("Cuenca","Drenajes"), 
       col    = c("#D55E00","#0072B2"),
       lty    = c(6,1), 
       lwd    = c(2,1), 
       bty    = "o", bg = "white", cex = 0.6)
mtext("Zoom — Cuenca Aguas de Ramón, Sentinel-2 RGB (B4-B3-B2)",
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)

# Visualización de una banda con vectores (zoom)
par(mar = c(4, 4, 1, 1), oma = c(1.5, 1, 3, 1))
plot(img_crop$B3, stretch = "hist", axes = TRUE)
plot(cuenca_crop, col = NA, border = "#D55E00", lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(dren_crop,  col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.01, 0.05), xpd = NA,
       legend = c("Cuenca","Drenajes"), 
       col    = c("#D55E00","#0072B2"),
       lty    = c(6,1), 
       lwd    = c(2,1), 
       bty    = "o", bg = "white", cex = 0.6)
mtext("Zoom — Cuenca Aguas de Ramón, Sentinel-2 Banda 3",
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)

############################################
## 3) Estadísticas de base sobre la imagen
############################################

## Extracción de valores a data.frame (una columna por banda)
vals <- values(img)
vals <- data.frame(vals)   # Estructura tabular para cálculos y gráficos
print(vals)                # Vista rápida (opcional)

## Histograma con estadísticos para una banda de interés
b_sel <- "B3"              # Banda seleccionada para ejemplo
x     <- vals[[b_sel]]

op <- par(mar = c(4,4,2,1))
h <- hist(x,
          main = paste("Histograma de", b_sel),
          xlab = "Valor", ylab = "Frecuencia",
          col  = "#56B4E9", border = "white")

mn <- min(x, na.rm = TRUE)
mx <- max(x, na.rm = TRUE)
me <- mean(x, na.rm = TRUE)
md <- median(x, na.rm = TRUE)

abline(v = c(mn, mx), col = "#56B4E9", lty = 2, lwd = 1)  # Mínimo y máximo
abline(v = md,           col = "#009E73", lty = 3, lwd = 2) # Mediana
abline(v = me,           col = "#D55E00",       lwd = 2)          # Media

legend("topright", inset = c(0.25, 0.05),
       legend = c(paste0("Min: ", round(mn, 3)),
                  paste0("Max: ", round(mx, 3)),
                  paste0("Mean: ", round(me, 3)),
                  paste0("Median: ", round(md, 3))),
       col = c("#56B4E9","#56B4E9","#D55E00","#009E73"),
       lty = c(2,2,1,3), lwd = c(1,1,2,2),
       bty = "o", bg = "white", cex = 0.9)
par(op)

## Resumen estadístico por banda (min, max, mean, sd desde el raster; cuantiles desde vals)
stat_core <- as.data.frame(global(img, c("min","max","mean","sd"), na.rm = TRUE))
stat_core$Banda <- names(img)

qs <- apply(vals, 2, quantile, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)  # Q25, Mediana, Q75
qs <- t(qs)
qs_df <- data.frame(Banda = rownames(qs),
                    Q25 = qs[, "25%"],
                    Mediana = qs[, "50%"],
                    Q75 = qs[, "75%"],
                    row.names = NULL)

stat_band <- stat_core %>%
  rename(Mínimo = min, Máximo = max, Media = mean, Desviación = sd) %>%
  left_join(qs_df, by = "Banda") %>%
  mutate(across(where(is.numeric), \(z) round(z, 2))) %>%
  relocate(Banda, Media, Mediana, Mínimo, Máximo, Desviación, Q25, Q75) %>%
  arrange(match(Banda, names(vals)))  # Orden consistente con las columnas

print(stat_band)

## Tabla formateada con gt
tabla_estadisticas <- stat_band %>%
  gt() %>%
  tab_header(
    title = "Estadísticas descriptivas por banda",
    subtitle = "Imagen Sentinel-2 — Cuenca Aguas de Ramón"
  ) %>%
  cols_label(
    Banda = "Banda",
    Media = "Media",
    Mediana = "Mediana",
    Mínimo = "Mínimo",
    Máximo = "Máximo",
    Desviación = "Desv. Est.",
    Q25 = "Percentil 25",
    Q75 = "Percentil 75"
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())

print(tabla_estadisticas)

## Paneles de histogramas (frecuencia y densidad) con líneas de referencia por banda

# Preparación única de datos (formato largo + estadísticos de referencia)
vals_long <- vals %>%
  pivot_longer(cols = everything(), names_to = "Banda", values_to = "Valor") %>%
  mutate(Banda = factor(Banda, levels = names(vals))) %>%
  left_join(stat_band, by = "Banda")

# Parámetros de panel
n_bandas <- ncol(vals)
n_col <- ceiling(sqrt(n_bandas))
n_row <- ceiling(n_bandas / n_col)

# Capas comunes a ambos gráficos
capas_comunes <- list(
  geom_vline(aes(xintercept = Media,   colour = "Media",   linetype = "Media"),   linewidth = 0.8),
  geom_vline(aes(xintercept = Mínimo,  colour = "Mínimo",  linetype = "Mínimo"),  linewidth = 0.6),
  geom_vline(aes(xintercept = Máximo,  colour = "Máximo",  linetype = "Máximo"),  linewidth = 0.6),
  geom_vline(aes(xintercept = Mediana, colour = "Mediana", linetype = "Mediana"), linewidth = 0.6),
  facet_wrap(~ Banda, ncol = n_col, scales = "free"),
  scale_color_manual(values = c("Media" = "#D55E00", "Mediana" = "#009E73",
                                "Mínimo" = "#56B4E9", "Máximo" = "#56B4E9")),
  scale_linetype_manual(values = c("Media" = "solid", "Mediana" = "dotdash",
                                   "Mínimo" = "dashed", "Máximo" = "dashed")),
  theme_minimal(),
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_text(face = "bold"))
)

# Base ggplot (reutilizable)
g_base <- ggplot(vals_long, aes(x = Valor))

# Histogramas de FRECUENCIA
histogramas_frecuencia <- g_base +
  geom_histogram(fill = "#56B4E9", alpha = 0.7, bins = 30, colour = "white") +
  capas_comunes +
  labs(title = "Histogramas de frecuencia por banda",
       subtitle = "Líneas de referencia (Media, Mediana, Mínimo, Máximo)",
       x = "Valor", y = "Frecuencia",
       colour = "Estadísticos", linetype = "Estadísticos")

print(histogramas_frecuencia)

# Histogramas de DENSIDAD
histogramas_densidad <- g_base +
  geom_histogram(aes(y = after_stat(density)), fill = "#56B4E9", alpha = 0.7, bins = 30) +
  capas_comunes +
  labs(title = "Distribución de valores por banda",
       subtitle = "Líneas de referencia (Media, Mediana, Mínimo, Máximo)",
       x = "Valor", y = "Densidad",
       colour = "Estadísticos", linetype = "Estadísticos")

print(histogramas_densidad)

############################################
## 4) Imagen enmascarada a la cuenca: visualización y estadísticas
############################################

## Enmascarar la imagen a la cuenca
img_cuen <- mask(img, cuenca)    # Raster con NA fuera del polígono de cuenca
structure(img_cuen)              # Inspección básica

## Visualización RGB (cuenca)
op <- par(mar = c(4,4,1,1), oma = c(1.5,1,3,1))
plotRGB(img_cuen, r = 4, g = 3, b = 2, stretch = "hist",
        axes = TRUE, maxcell = 5e5, asp = 1)
plot(cuenca,   col = NA, border = "#D55E00",  lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(drenajes, col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.25, 0.02), xpd = NA,
       legend = c("Cuenca", "Drenajes"),
       col    = c("#D55E00", "#0072B2"),
       lty    = c(6, 1),
       lwd    = c(2, 1),
       bty    = "o", bg = "white", cex = 0.6)
mtext("Cuenca Aguas de Ramón — Sentinel-2 RGB (B4-B3-B2)",
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)
par(op)

## Visualización de una banda (cuenca)
op <- par(mar = c(4,4,1,1), oma = c(1.5,1,3,1))
plot(img_cuen$B3, stretch = "hist", axes = TRUE)
plot(cuenca,   col = NA, border = "#D55E00",  lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(drenajes, col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.25, 0.02), xpd = NA,
       legend = c("Cuenca", "Drenajes"),
       col    = c("#D55E00", "#0072B2"),
       lty    = c(6, 1),
       lwd    = c(2, 1),
       bty    = "o", bg = "white", cex = 0.6)
mtext("Cuenca Aguas de Ramón — Sentinel-2 Banda 3",
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)
par(op)

## Extracción de valores dentro de la cuenca
vals_cuen <- terra::extract(img_cuen, cuenca, df = TRUE)  # Incluye columna ID
print(vals_cuen)

## Reorganización a formato largo para gráficos y resúmenes
cuen_long <- vals_cuen %>%
  dplyr::select(-ID) %>%
  tidyr::pivot_longer(everything(),
                      names_to = "Banda",
                      values_to = "Valor") %>%
  dplyr::mutate(Banda = factor(Banda, levels = names(img_cuen)))

## Resúmenes básicos (como en la imagen completa, ahora en cuenca)
stat_band_cuen  <- summary(vals_cuen[, -1])                               # Resumen base
stat_band_cuen1 <- global(img_cuen, c("mean","min","max","sd"), na.rm=TRUE) # Global terra
print(stat_band_cuen)
print(stat_band_cuen1)

## Estadísticas descriptivas por banda (cuenca)
stat_cuen <- cuen_long %>%
  dplyr::group_by(Banda) %>%
  dplyr::summarise(
    Mean   = mean(Valor,   na.rm = TRUE),
    Median = median(Valor, na.rm = TRUE),
    Min    = min(Valor,    na.rm = TRUE),
    Q25    = quantile(Valor, 0.25, na.rm = TRUE),
    Q75    = quantile(Valor, 0.75, na.rm = TRUE),
    Max    = max(Valor,    na.rm = TRUE),
    SD     = sd(Valor,     na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::arrange(match(Banda, names(img_cuen)))  # Orden consistente B1, B2, B3, ...

print(stat_cuen)

## Tabla gt (cuenca)
tabla_cuen <- stat_cuen %>%
  gt() %>%
  tab_header(
    title = "Estadísticas descriptivas por banda — Extensión de cuenca",
    subtitle = "Imagen Sentinel-2 enmascarada a la cuenca Aguas de Ramón"
  ) %>%
  cols_label(
    Banda  = "Banda",
    Mean   = "Media",
    Median = "Mediana",
    Min    = "Mínimo",
    Q25    = "Percentil 25",
    Q75    = "Percentil 75",
    Max    = "Máximo",
    SD     = "Desv. Est."
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels()) %>%
  tab_style(style = cell_fill(color = "#56B4E9"),
            locations = cells_body(columns = Mean)) %>%
  tab_style(style = cell_fill(color = "lightgreen"),
            locations = cells_body(columns = Median))
print(tabla_cuen)

## Histograma de B3 en cuenca con líneas de referencia
x <- values(img_cuen$B3)
op <- par(mar = c(4,4,2,1))
h <- hist(x,
          main = "Histograma de B3 - Cuenca Aguas de Ramón",
          xlab = "Valor", ylab = "Frecuencia",
          col  = "#56B4E9", border = "white")

mn <- min(x, na.rm = TRUE)
mx <- max(x, na.rm = TRUE)
me <- mean(x, na.rm = TRUE)
md <- median(x, na.rm = TRUE)

abline(v = c(mn, mx), col = "#56B4E9", lty = 2, lwd = 1)
abline(v = md,       col = "#009E73", lty = 3, lwd = 2)
abline(v = me,       col = "#D55E00",       lwd = 2)

legend("topright", inset = c(0.25, 0.05),
       legend = c(
         paste0("Mínimo: ", round(mn, 3)),
         paste0("Máximo: ", round(mx, 3)),
         paste0("Media: ",  round(me, 3)),
         paste0("Mediana: ",round(md, 3))
       ),
       col = c("#56B4E9","#56B4E9","#D55E00","#009E73"),
       lty = c(2,2,1,3), lwd = c(1,1,2,2),
       bty = "o", bg = "white", cex = 0.9)
par(op)

## Paneles por banda (cuenca): frecuencia y densidad (reutilización de capas)
# Preparación única (estadísticos de referencia ya en stat_cuen)
cuen_long_ref <- cuen_long %>% dplyr::left_join(stat_cuen, by = "Banda")

# Parámetros de panel
n_bandas_c <- nlevels(cuen_long$Banda)
n_col_c    <- ceiling(sqrt(n_bandas_c))

# Capas comunes
capas_comunes_c <- list(
  geom_vline(aes(xintercept = Mean,   colour = "Media",   linetype = "Media"),   linewidth = 0.7),
  geom_vline(aes(xintercept = Median, colour = "Mediana", linetype = "Mediana"), linewidth = 0.6),
  geom_vline(aes(xintercept = Min,    colour = "Mínimo",  linetype = "Mínimo"),  linewidth = 0.5),
  geom_vline(aes(xintercept = Max,    colour = "Máximo",  linetype = "Máximo"),  linewidth = 0.5),
  facet_wrap(~ Banda, ncol = n_col_c, scales = "free"),
  scale_color_manual(values = c("Media" = "#D55E00", "Mediana" = "#009E73",
                                "Mínimo" = "#0072B2", "Máximo" = "#0072B2")),
  scale_linetype_manual(values = c("Media" = "solid", "Mediana" = "dotdash",
                                   "Mínimo" = "dashed", "Máximo" = "dashed")),
  theme_minimal(),
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_text(face = "bold"))
)

g_base_c <- ggplot(cuen_long_ref, aes(x = Valor))

# Frecuencia
cuen_panel_freq <- g_base_c +
  geom_histogram(fill = "#56B4E9", alpha = 0.7, bins = 30, colour = "white") +
  capas_comunes_c +
  labs(title = "Cuenca — histogramas de frecuencia por banda",
       subtitle = "Líneas de referencia (Media, Mediana, Mínimo, Máximo)",
       x = "Valor", y = "Frecuencia",
       colour = "Estadísticos", linetype = "Estadísticos")
print(cuen_panel_freq)

# Densidad
cuen_panel_dens <- g_base_c +
  geom_histogram(aes(y = after_stat(density)), fill = "#56B4E9", alpha = 0.7, bins = 30) +
  capas_comunes_c +
  labs(title = "Cuenca — distribución de valores por banda",
       subtitle = "Líneas de referencia (Media, Mediana, Mínimo, Máximo)",
       x = "Valor", y = "Densidad",
       colour = "Estadísticos", linetype = "Estadísticos")
print(cuen_panel_dens)
############################################
## 5) Estadísticas de base por variable (Veg_arborea_AdeR.shp)
############################################

## Lectura y revisión del shapefile del catastro de bosque nativo
veg_arb <- vect(here("data", "raw", "shapes", "veg_arborea_aguas_de_ramon.shp"))
structure(veg_arb)
print(names(veg_arb))

## Funcion paleta de colores sin azules u otros oscuros
generar_paleta_verdes <- function(n_colores) {
  colores_verdes <- c("#FFFFCC", "#D9F0A3", "#009E73", "#78C679", "#41AB5D", "#238443", "#006837")
  colorRampPalette(colores_verdes)(n_colores)
}

## Variable a visualizar (importante)
variable <- "ID_ESP1" 
sort(table(veg_arb[[variable]], useNA = "ifany"), decreasing = TRUE)  # Muestra categorías y conteos

## Verificar que la variable existe
if (!variable %in% names(veg_arb)) {
  stop(paste("La variable", variable, "no existe en el shapefile. Variables disponibles:", 
             paste(names(veg_arb), collapse = ", ")))
}

## Obtener categorías únicas de la variable seleccionada
categorias <- sort(unique(veg_arb[[variable, drop = TRUE]]))
print(paste("Número de categorías:", length(categorias)))
print("Categorías encontradas:")
print(categorias)

colores <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")[seq_along(categorias)]  # Okabe-Ito (categorías)

## Visualización en la extensión nativa del shapefile
ext_veg <- ext(veg_arb)
img_veg_bbox <- crop(img, ext_veg)

op <- par(mar = c(4,4,1,1), oma = c(1.5,1,3,1))
plotRGB(img_veg_bbox, r = 4, g = 3, b = 2, stretch = "hist",
        axes = TRUE, maxcell = 5e5, asp = 1)
plot(veg_arb, col = colores[as.factor(veg_arb[[variable, drop = TRUE]])], border = "black", add = TRUE)
legend("bottomleft", inset = c(0.28, 0.05), xpd = NA,
       legend = categorias, fill = colores, border = "black",
       bty = "o", bg = "white", cex = 0.7, title = variable)
mtext(paste("Vegetación arbórea — Variable:", variable),
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)
# NOTA: este mapa NO está recortado a la cuenca; muestra la extensión nativa del shapefile
mtext("Extensión nativa del shapefile (sin recorte a cuenca)",
      side = 3, outer = TRUE, line = 0, cex = 0.9, font = 3)

par(op)

## Recorte de vegetación a la cuenca
veg_arb_valid <- terra::vect(sf::st_make_valid(sf::st_as_sf(veg_arb)))
veg_arb_c <- terra::intersect(veg_arb_valid, cuenca)

op <- par(mar = c(4,4,1,1), oma = c(1.5,1,3,1))
plotRGB(img_cuen, r = 4, g = 3, b = 2, stretch = "hist",
        axes = TRUE, maxcell = 5e5, asp = 1)
plot(cuenca, col = NA, border = "#D55E00", lwd = 2, lty = 6, add = TRUE, axes = FALSE)
plot(veg_arb_c, col = colores[as.factor(veg_arb_c[[variable, drop = TRUE]])], border = "black", add = TRUE)
plot(drenajes, col = "#0072B2", alpha = 0.5, lwd = 1, lty = 1, add = TRUE, axes = FALSE)
legend("bottomleft", inset = c(0.20, 0.05), xpd = NA,
       legend = categorias, fill = colores, border = "black",
       bty = "o", bg = "white", cex = 0.7, title = variable)
mtext(paste("Vegetación arbórea en cuenca — Variable:", variable),
      side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)
par(op)

############################################
## 6) Respuesta espectral por grupo (bandas de vegetación) — cuenca
############################################

## Selección de variable de agrupación y bandas de interés
# La variable de agrupación reutiliza la ya definida en el bloque anterior.
grupo_var  <- variable
# Bandas asociadas a vegetación (ajustable según disponibilidad de la imagen) # Landsat 8="B3","B4","B5","B6","B7"
bandas_veg <- intersect(names(img_cuen), c("B3","B4","B8","B11","B12")) #Sentinel-2 

# Control de existencia
stopifnot(grupo_var %in% names(veg_arb_c))
stopifnot(length(bandas_veg) > 0)

## Extracción de valores espectrales dentro de la cuenca
# Se extraen solo las bandas de interés; exact = TRUE considera intersecciones parciales de píxeles.
vals_esp <- terra::extract(img_cuen[[bandas_veg]], veg_arb_c, df = TRUE, exact = TRUE)

vals_esp$w <- vals_esp$fraction; vals_esp$fraction <- NULL  # Peso de área: fracción del píxel dentro del polígono

# Anexar etiqueta de grupo desde la tabla de atributos (ID indexa filas del SpatVector recortado)
att <- as.data.frame(veg_arb_c)
vals_esp$Grupo <- att[vals_esp$ID, grupo_var, drop = TRUE]

# Control de NA en la variable de agrupación
vals_esp <- vals_esp[!is.na(vals_esp$Grupo), ]
print(vals_esp)  # Inspección opcional

## Reorganización a formato largo y factores ordenados
esp_long <- vals_esp %>%
  dplyr::select(-ID) %>%
  tidyr::pivot_longer(cols = tidyselect::all_of(bandas_veg),
                      names_to = "Banda",
                      values_to = "Valor") %>%
  dplyr::mutate(
    Grupo = factor(Grupo),
    Banda = factor(Banda, levels = bandas_veg)
  )

## Estadísticas resumidas por especie/grupo (todas las bandas colapsadas)
stat_grupo <- esp_long %>%
  dplyr::group_by(Grupo) %>%
  dplyr::summarise(
    Media   = stats::weighted.mean(Valor, w, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Mínimo  = min(Valor,    na.rm = TRUE),
    Máximo  = max(Valor,    na.rm = TRUE),
    SD      = sqrt(stats::weighted.mean((Valor - stats::weighted.mean(Valor, w, na.rm = TRUE))^2, w, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::arrange(Grupo)

print(stat_grupo)

# Tabla gt por especie/grupo (colapsada)
tabla_grupo <- stat_grupo %>%
  gt() %>%
  tab_header(
    title = "Estadísticas resumidas por grupo (todas las bandas)",
    subtitle = "Imagen Sentinel-2 enmascarada a cuenca"
  ) %>%
  cols_label(
    Grupo   = "Grupo",
    Media   = "Media",
    Mediana = "Mediana",
    Mínimo  = "Mínimo",
    Máximo  = "Máximo",
    SD      = "Desv. Est."
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())
print(tabla_grupo)

## Panel de histogramas por especie/grupo(densidad; colapsado)
panel_grupo <- esp_long %>%
  dplyr::left_join(stat_grupo, by = "Grupo") %>%
  ggplot(aes(x = Valor, weight = w)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 30, fill = "#56B4E9", alpha = 0.7, colour = "white") +
  geom_vline(aes(xintercept = Media,   colour = "Media",   linetype = "Media"),   linewidth = 0.7) +
  geom_vline(aes(xintercept = Mediana, colour = "Mediana", linetype = "Mediana"), linewidth = 0.6) +
  geom_vline(aes(xintercept = Mínimo,  colour = "Mínimo",  linetype = "Mínimo"),  linewidth = 0.5) +
  geom_vline(aes(xintercept = Máximo,  colour = "Máximo",  linetype = "Máximo"),  linewidth = 0.5) +
  facet_wrap(~ Grupo, scales = "free") +
  labs(title = "Distribución de valores por grupo (todas las bandas)",
       subtitle = "Líneas de referencia: Media, Mediana, Mínimo y Máximo",
       x = "Valor", y = "Densidad",
       colour = "Estadísticos", linetype = "Estadísticos") +
  scale_color_manual(values = c("Media" = "#D55E00", "Mediana" = "#009E73",
                                "Mínimo" = "#56B4E9", "Máximo" = "#56B4E9")) +
  scale_linetype_manual(values = c("Media" = "solid", "Mediana" = "dotdash",
                                   "Mínimo" = "dashed", "Máximo" = "dashed")) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_text(face = "bold"))
print(panel_grupo)

## Estadísticas por especie/grupo y banda (respuesta espectral desagregada)
stat_grupo_banda <- esp_long %>%
  dplyr::group_by(Grupo, Banda) %>%
  dplyr::summarise(
    Media   = stats::weighted.mean(Valor, w, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Mínimo  = min(Valor,    na.rm = TRUE),
    Q25     = quantile(Valor, 0.25, na.rm = TRUE),
    Q75     = quantile(Valor, 0.75, na.rm = TRUE),
    Máximo  = max(Valor,    na.rm = TRUE),
    SD      = sqrt(stats::weighted.mean((Valor - stats::weighted.mean(Valor, w, na.rm = TRUE))^2, w, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::arrange(Grupo, match(Banda, bandas_veg))

print(stat_grupo_banda)

# Tabla gt por especie/grupo y banda (compacta)
tabla_grupo_banda <- stat_grupo_banda %>%
  gt() %>%
  tab_header(
    title = "Estadísticas por grupo y banda",
    subtitle = "Bandas de vegetación en Sentinel-2 — cuenca"
  ) %>%
  cols_label(
    Grupo   = "Grupo",
    Banda   = "Banda",
    Media   = "Media",
    Mediana = "Mediana",
    Mínimo  = "Mínimo",
    Q25     = "P25",
    Q75     = "P75",
    Máximo  = "Máximo",
    SD      = "Desv. Est."
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())
print(tabla_grupo_banda)

## Histogramas por especie/grupo y banda (frecuencia) — subconjunto de grupos
# Selección de grupos (subconjunto)
veg_sub <- c("QS", "CA")

# Filtrado a los especie/grupo seleccionados
esp_long_sub <- esp_long %>%
  dplyr::filter(Grupo %in% veg_sub) %>%
  dplyr::mutate(Grupo = factor(Grupo, levels = veg_sub))

# Estadísticos por banda y especie/grupo para líneas de referencia
ref_sub <- esp_long_sub %>%
  dplyr::group_by(Grupo, Banda) %>%
  dplyr::summarise(
    Media   = stats::weighted.mean(Valor, w, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Mínimo  = min(Valor,    na.rm = TRUE),
    Máximo  = max(Valor,    na.rm = TRUE),
    .groups = "drop"
  )

# Panel compacto con líneas de Media, Mediana, Mínimo y Máximo
panel_grupo_banda_sub <- ggplot(esp_long_sub, aes(x = Valor, weight = w)) +
  geom_histogram(fill = "#56B4E9", alpha = 0.7, bins = 30, colour = "white") +
  geom_vline(data = ref_sub, aes(xintercept = Media,   colour = "Media",   linetype = "Media"),   linewidth = 0.7) +
  geom_vline(data = ref_sub, aes(xintercept = Mediana, colour = "Mediana", linetype = "Mediana"), linewidth = 0.6) +
  geom_vline(data = ref_sub, aes(xintercept = Mínimo,  colour = "Mínimo",  linetype = "Mínimo"),  linewidth = 0.5) +
  geom_vline(data = ref_sub, aes(xintercept = Máximo,  colour = "Máximo",  linetype = "Máximo"),  linewidth = 0.5) +
  facet_grid(Grupo ~ Banda, scales = "free_y") +
  labs(title = "Histogramas de frecuencia por grupo y banda",
       subtitle = paste("Grupos:", paste(veg_sub, collapse = " vs ")),
       x = "Valor", y = "Frecuencia",
       colour = "Estadísticos", linetype = "Estadísticos") +
  scale_color_manual(values = c("Media" = "#D55E00", "Mediana" = "#009E73",
                                "Mínimo" = "#56B4E9", "Máximo" = "#56B4E9")) +
  scale_linetype_manual(values = c("Media" = "solid", "Mediana" = "dotdash",
                                   "Mínimo" = "dashed", "Máximo" = "dashed")) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_text(face = "bold"))

print(panel_grupo_banda_sub)

## Estadísticas descriptivas — subconjunto de especie/grupo (veg_sub)

# Por especie/grupo (todas las bandas colapsadas)
stat_sub <- esp_long_sub %>%
  dplyr::group_by(Grupo) %>%
  dplyr::summarise(
    Media   = stats::weighted.mean(Valor, w, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Mínimo  = min(Valor,    na.rm = TRUE),
    Máximo  = max(Valor,    na.rm = TRUE),
    SD      = sqrt(stats::weighted.mean((Valor - stats::weighted.mean(Valor, w, na.rm = TRUE))^2, w, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::arrange(Grupo)

print(stat_sub)

# Tabla gt por especie/grupo (subconjunto)
tabla_sub <- stat_sub %>%
  gt() %>%
  tab_header(
    title    = "Estadísticas resumidas por grupo (subconjunto veg_sub)",
    subtitle = "Imagen Sentinel-2 enmascarada a cuenca"
  ) %>%
  cols_label(
    Grupo   = "Grupo",
    Media   = "Media",
    Mediana = "Mediana",
    Mínimo  = "Mínimo",
    Máximo  = "Máximo",
    SD      = "Desv. Est."
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())
print(tabla_sub)

# Por banda y especie/grupo (bandas separadas en el subconjunto)
stat_sub_banda <- esp_long_sub %>%
  dplyr::group_by(Grupo, Banda) %>%
  dplyr::summarise(
    Media   = stats::weighted.mean(Valor, w, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Mínimo  = min(Valor,    na.rm = TRUE),
    Q25     = quantile(Valor, 0.25, na.rm = TRUE),
    Q75     = quantile(Valor, 0.75, na.rm = TRUE),
    Máximo  = max(Valor,    na.rm = TRUE),
    SD      = sqrt(stats::weighted.mean((Valor - stats::weighted.mean(Valor, w, na.rm = TRUE))^2, w, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::arrange(Grupo, match(Banda, bandas_veg))

print(stat_sub_banda)

# Tabla gt por banda y especie/grupo (subconjunto)
tabla_sub_banda <- stat_sub_banda %>%
  gt() %>%
  tab_header(
    title    = "Estadísticas por banda y grupo (subconjunto veg_sub)",
    subtitle = "Bandas de vegetación en Sentinel-2 — cuenca"
  ) %>%
  cols_label(
    Grupo   = "Grupo",
    Banda   = "Banda",
    Media   = "Media",
    Mediana = "Mediana",
    Mínimo  = "Mínimo",
    Q25     = "P25",
    Q75     = "P75",
    Máximo  = "Máximo",
    SD      = "Desv. Est."
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())
print(tabla_sub_banda)

###############################################################
# 7) Cálculo de NDVI y NDWI sobre la imagen recortada a la cuenca
###############################################################

# Comprobación y cálculo de índices (NDVI y NDWI de vegetación) sobre la imagen en cuenca
# Referencias por sensor:
# - Sentinel-2 MSI:  Verde=B3, Rojo=B4, NIR=B8, SWIR1=B11
# - Landsat 8/9 OLI: Verde=B3, Rojo=B4, NIR=B5, SWIR1=B6
# Nota: NDWI de McFeeters (agua abierta) usa (Verde−NIR)/(Verde+NIR).
# Aquí se usa NDWI de Gao (1996) para contenido hídrico de vegetación (a.k.a. NDMI): (NIR−SWIR1)/(NIR+SWIR1).

## Sentinel-2 
# Cambiar
nir_band   <- "B8"   # NIR
red_band   <- "B4"   # Rojo
green_band <- "B3"   # Verde (se mantiene por si se requiere comparar)
swir1_band <- "B11"  # SWIR1

## Landsat 8/9 
# nir_band   <- "B5"
# red_band   <- "B4"
# green_band <- "B3"
# swir1_band <- "B6"

# Comprobación de presencia de bandas
stopifnot(all(c(nir_band, red_band, green_band, swir1_band) %in% names(img_cuen)))

# Extracción de bandas
nir   <- img_cuen[[nir_band]]
red   <- img_cuen[[red_band]]
green <- img_cuen[[green_band]]
swir1 <- img_cuen[[swir1_band]]

# Cálculo de índices (evitando división por cero)
ndvi     <- terra::ifel((nir + red)   == 0, NA, (nir - red)   / (nir + red));    names(ndvi)    <- "NDVI"
ndwi_veg <- terra::ifel((nir + swir1) == 0, NA, (nir - swir1) / (nir + swir1));  names(ndwi_veg) <- "NDWI_veg"  # Gao (1996), NDMI
ndwi     <- ndwi_veg

## Visualización de NDVI y NDWI con capas vectoriales
# Paleta en tonos verdes para evitar confusión con drenajes (azules)
pal_verdes <- generar_paleta_verdes(100)

op <- par(mfrow = c(1,2), mar = c(4,4,1,1), oma = c(1.5,1,3,1))
plot(ndvi, col = pal_verdes, main = "NDVI — cuenca", axes = TRUE)
plot(cuenca,   col = NA, border = "#D55E00",  lwd = 2, lty = 6, add = TRUE)
plot(drenajes, col = "#0072B2", lwd = 1, add = TRUE)

plot(ndwi, col = pal_verdes, main = "NDWI (vegetacion) — cuenca", axes = TRUE)
plot(cuenca,   col = NA, border = "#D55E00",  lwd = 2, lty = 6, add = TRUE)
plot(drenajes, col = "#0072B2", lwd = 1, add = TRUE)
mtext("Índices de vegetación y agua sobre imagen enmascarada a cuenca", side = 3, outer = TRUE, line = 1, cex = 1.2, font = 2)
par(op)

## Estadísticas descriptivas de NDVI y NDWI en cuenca
# Núcleo (min, max, media, sd) desde raster; cuantiles desde los valores
stat_ndvi_core <- as.data.frame(global(ndvi, c("min","max","mean","sd"), na.rm = TRUE))
stat_ndwi_core <- as.data.frame(global(ndwi, c("min","max","mean","sd"), na.rm = TRUE))
colnames(stat_ndvi_core) <- colnames(stat_ndwi_core) <- c("Mínimo","Máximo","Media","Desviación")

qs_ndvi <- quantile(values(ndvi), probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
qs_ndwi <- quantile(values(ndwi), probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

stat_ndvi <- cbind(Índice = "NDVI",
                   stat_ndvi_core,
                   Q25 = qs_ndvi[[1]], Mediana = qs_ndvi[[2]], Q75 = qs_ndvi[[3]])

stat_ndwi <- cbind(Índice = "NDWI",
                   stat_ndwi_core,
                   Q25 = qs_ndwi[[1]], Mediana = qs_ndwi[[2]], Q75 = qs_ndwi[[3]])

stat_idx <- dplyr::bind_rows(stat_ndvi, stat_ndwi) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::relocate(Índice, Media, Mediana, Mínimo, Máximo, Desviación, Q25, Q75)

print(stat_idx)

## Tabla gt de estadísticas por índice
tabla_idx <- stat_idx %>%
  gt() %>%
  tab_header(
    title = "Estadísticas descriptivas — NDVI y NDWI",
    subtitle = "Cálculo sobre imagen Sentinel-2 enmascarada a la cuenca"
  ) %>%
  cols_label(
    Índice      = "Índice",
    Media       = "Media",
    Mediana     = "Mediana",
    Mínimo      = "Mínimo",
    Máximo      = "Máximo",
    Desviación  = "Desv. Est.",
    Q25         = "Percentil 25",
    Q75         = "Percentil 75"
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())

print(tabla_idx)

## Histogramas con líneas de referencia (NDVI y NDWI)
# NDVI
x_ndvi <- values(ndvi)
op <- par(mfrow = c(1,2), mar = c(4,4,2,1))
h1 <- hist(x_ndvi, main = "Histograma NDVI — cuenca",
           xlab = "NDVI", ylab = "Frecuencia",
           col  = "#56B4E9", border = "white")
mn <- min(x_ndvi, na.rm = TRUE); mx <- max(x_ndvi, na.rm = TRUE)
me <- mean(x_ndvi, na.rm = TRUE); md <- median(x_ndvi, na.rm = TRUE)
abline(v = c(mn, mx), col = "#56B4E9", lty = 2, lwd = 1)
abline(v = md,        col = "#009E73", lty = 3, lwd = 2)
abline(v = me,        col = "#D55E00",       lwd = 2)

# NDWI
x_ndwi <- values(ndwi)
h2 <- hist(x_ndwi, main = "Histograma NDWI — cuenca",
           xlab = "NDWI", ylab = "Frecuencia",
           col  = "#56B4E9", border = "white")
mn2 <- min(x_ndwi, na.rm = TRUE); mx2 <- max(x_ndwi, na.rm = TRUE)
me2 <- mean(x_ndwi, na.rm = TRUE); md2 <- median(x_ndwi, na.rm = TRUE)
abline(v = c(mn2, mx2), col = "#56B4E9", lty = 2, lwd = 1)
abline(v = md2,        col = "#009E73", lty = 3, lwd = 2)
abline(v = me2,        col = "#D55E00",       lwd = 2)
par(op)

###############################################################
# 8) Estadísticas de NDVI y NDWI (vegetación) por variable en cuenca
###############################################################

# Requiere: 'ndvi' y 'ndwi_veg' calculados en el punto 7 y 'veg_arb_c' (recortado a cuenca)
stopifnot(exists("ndvi"), exists("ndwi_veg"), inherits(veg_arb_c, "SpatVector"))

# Subconjunto de grupos a comparar (de la variable seleccionada en el bloque 5)
veg_sub <- c("QS", "CA")   # ajustar para otro grupo

# Extracción de NDVI y NDWI_veg por polígonos (pondera intersecciones de píxeles)
vals_idx <- terra::extract(c(ndvi, ndwi_veg), veg_arb_c, df = TRUE, exact = TRUE)

vals_idx$w <- vals_idx$fraction; vals_idx$fraction <- NULL  # Peso de área: fracción del píxel dentro del polígono

# Anexar etiqueta de especie/grupo desde atributos de 'veg_arb_c'
att <- as.data.frame(veg_arb_c)
grupo_var <- variable  # reutiliza la variable ya definida (ejem "ID_ESP1")
vals_idx$Grupo <- att[vals_idx$ID, grupo_var, drop = TRUE]

# Filtrar a los especie/grupos de interés (dentro de cuenca por definición de veg_arb_c)
idx_long_sub <- vals_idx %>%
  dplyr::filter(!is.na(Grupo), Grupo %in% veg_sub) %>%
  tidyr::pivot_longer(cols = c("NDVI","NDWI_veg"),
                      names_to = "Índice",
                      values_to = "Valor") %>%
  dplyr::mutate(
    Grupo  = factor(Grupo, levels = veg_sub),
    Índice = factor(Índice, levels = c("NDVI","NDWI_veg"))
  )

##Estadísticas descriptivas por índice y especie/grupo (veg_sub)
stat_idx_sub <- idx_long_sub %>%
  dplyr::group_by(Grupo, Índice) %>%
  dplyr::summarise(
    Media   = stats::weighted.mean(Valor, w, na.rm = TRUE),
    Mediana = median(Valor, na.rm = TRUE),
    Mínimo  = min(Valor,    na.rm = TRUE),
    Q25     = quantile(Valor, 0.25, na.rm = TRUE),
    Q75     = quantile(Valor, 0.75, na.rm = TRUE),
    Máximo  = max(Valor,    na.rm = TRUE),
    SD      = sqrt(stats::weighted.mean((Valor - stats::weighted.mean(Valor, w, na.rm = TRUE))^2, w, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3))) %>%
  dplyr::arrange(Índice, Grupo)

print(stat_idx_sub)

# Tabla gt Est descrip por índice y especie/grupo (veg_sub)
tabla_idx_sub <- stat_idx_sub %>%
  gt() %>%
  tab_header(
    title    = "Estadísticas por índice y grupo (subconjunto veg_sub)",
    subtitle = paste("Grupos:", paste(veg_sub, collapse = " vs "), "— imagen en cuenca")
  ) %>%
  cols_label(
    Grupo   = "Grupo",
    Índice  = "Índice",
    Media   = "Media",
    Mediana = "Mediana",
    Mínimo  = "Mínimo",
    Q25     = "P25",
    Q75     = "P75",
    Máximo  = "Máximo",
    SD      = "Desv. Est."
  ) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())

print(tabla_idx_sub)

##Histogramas por índice y especie/grupo con líneas de referencia (veg_sub)
# Estadísticos para líneas de referencia en cada panel
ref_idx_sub <- stat_idx_sub %>%
  dplyr::select(Grupo, Índice, Media, Mediana, Mínimo, Máximo)

panel_idx_sub <- ggplot(idx_long_sub, aes(x = Valor, weight = w)) +
  geom_histogram(fill = "#56B4E9", alpha = 0.7, bins = 30, colour = "white") +
  geom_vline(data = ref_idx_sub, aes(xintercept = Media,   colour = "Media",   linetype = "Media"),   linewidth = 0.7) +
  geom_vline(data = ref_idx_sub, aes(xintercept = Mediana, colour = "Mediana", linetype = "Mediana"), linewidth = 0.6) +
  geom_vline(data = ref_idx_sub, aes(xintercept = Mínimo,  colour = "Mínimo",  linetype = "Mínimo"),  linewidth = 0.5) +
  geom_vline(data = ref_idx_sub, aes(xintercept = Máximo,  colour = "Máximo",  linetype = "Máximo"),  linewidth = 0.5) +
  facet_grid(Grupo ~ Índice, scales = "free_y") +
  labs(title = "Histogramas de NDVI y NDWI (vegetación) por grupo",
       subtitle = paste("Grupos:", paste(veg_sub, collapse = " vs ")),
       x = "Valor", y = "Frecuencia",
       colour = "Estadísticos", linetype = "Estadísticos") +
  scale_color_manual(values = c("Media" = "#D55E00", "Mediana" = "#009E73",
                                "Mínimo" = "#56B4E9", "Máximo" = "#56B4E9")) +
  scale_linetype_manual(values = c("Media" = "solid", "Mediana" = "dotdash",
                                   "Mínimo" = "dashed", "Máximo" = "dashed")) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_text(face = "bold"))

print(panel_idx_sub)


sensor <- "S2"  # sensor de la imagen ("S2" o "L8"); se usa en los nombres de los archivos
dir.create(here("figures"), showWarnings = FALSE); dir.create(here("output"), showWarnings = FALSE)

graficos <- list(bandas_densidad = histogramas_densidad,
                 cuenca_densidad = cuen_panel_dens,
                 QS_CA_bandas    = panel_grupo_banda_sub,
                 QS_CA_indices   = panel_idx_sub)
for (n in names(graficos)) {
  ggsave(here("figures", gsub("-", "_", tolower(paste0(n, "_", sensor, ".png")))),
         graficos[[n]], width = 12, height = 8, dpi = 300)
}

tablas <- list(stat_imagen = stat_band, stat_cuenca = stat_cuen,
               stat_grupo_banda = stat_grupo_banda, stat_QS_CA_banda = stat_sub_banda,
               stat_indices = stat_idx, stat_QS_CA_indices = stat_idx_sub)
for (n in names(tablas)) {
  write.csv(tablas[[n]], here("output", gsub("-", "_", tolower(paste0(n, "_", sensor, ".csv")))), row.names = FALSE)
}
