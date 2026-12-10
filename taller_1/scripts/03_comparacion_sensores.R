###############################################################
# Taller 1 — Comparación Sentinel-2 vs Landsat 8 + pruebas por especie
# Complementa 01_estadistica_sentinel2.R y 02_estadistica_landsat8.R (ejecutar DESPUÉS, en sesión limpia)
# Ejecutar abriendo taller_1.Rproj
###############################################################

rm(list = ls())
library(terra)
# Paleta Okabe-Ito (apta para daltonismo) para colores categóricos
library(here)  # rutas relativas al proyecto (taller_1.Rproj); sin setwd()
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)

dir_out <- here("output")   # tablas
dir_fig <- here("figures")  # figuras
dir.create(dir_fig, showWarnings = FALSE)
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

############################################
## 0) Lectura y verificaciones
############################################
s2 <- rast(here("data", "raw", "sentinel2_10m.tif"))
l8 <- rast(here("data", "raw", "landsat8_30m.tif"))
cuenca <- vect(here("data", "raw", "shapes", "cuenca_aguas_de_ramon.shp"))

names(s2); names(l8)          # confirmar nombres de las bandas
res(s2);   res(l8)            # 10 m vs 30 m
same.crs(s2, l8); same.crs(s2, cuenca)   # ambos deben dar TRUE

# Metadatos (buscar aquí la FECHA de cada imagen, para la dimensión temporal)
describe(here("data", "raw", "sentinel2_10m.tif"))
describe(here("data", "raw", "landsat8_30m.tif"))

## Bandas equivalentes entre sensores
equiv <- data.frame(
  Banda = c("Azul", "Verde", "Rojo", "NIR", "SWIR1", "SWIR2"),
  S2    = c("B2",   "B3",    "B4",   "B8",  "B11",   "B12"),
  L8    = c("B2",   "B3",    "B4",   "B5",  "B6",    "B7")
)
stopifnot(all(equiv$S2 %in% names(s2)), all(equiv$L8 %in% names(l8)))

s2b <- s2[[equiv$S2]]; names(s2b) <- paste0("S2_", equiv$Banda)
l8b <- l8[[equiv$L8]]; names(l8b) <- paste0("L8_", equiv$Banda)

############################################
## 1) Sentinel remuestreado a la grilla de Landsat (30 m)
############################################
# "average" = promedio de los píxeles de 10 m que caen en cada píxel de 30 m
s2_30 <- resample(s2b, l8b, method = "average")

par_sens <- mask(c(s2_30, l8b), cuenca)   # pila pareada, solo dentro de la cuenca

############################################
## 2) Funciones auxiliares
############################################
# Convierte la pila pareada en tabla larga: una fila por píxel y banda
pares_df <- function(r) {
  d <- as.data.frame(r, na.rm = TRUE)
  bind_rows(lapply(equiv$Banda, function(b)
    data.frame(Banda = b, S2 = d[[paste0("S2_", b)]], L8 = d[[paste0("L8_", b)]])))
}

# Métricas de concordancia por banda
metricas <- function(d) {
  d %>%
    group_by(Banda) %>%
    summarise(
      n          = n(),
      r          = cor(S2, L8),
      pendiente  = coef(lm(L8 ~ S2))[2],
      intercepto = coef(lm(L8 ~ S2))[1],
      sesgo      = mean(L8 - S2),                  # >0: Landsat más alto
      RMSE       = sqrt(mean((L8 - S2)^2)),
      RMSE_rel   = 100 * RMSE / mean(S2),          # % de la media de Sentinel
      .groups = "drop"
    ) %>%
    mutate(Banda = factor(Banda, levels = equiv$Banda)) %>%
    arrange(Banda) %>%
    mutate(across(where(is.numeric) & !n, ~ round(.x, 4)))
}

# Gráfico de dispersión con línea 1:1 (discontinua) y regresión (roja)
disp_plot <- function(d, titulo, n_max = 3000) {
  set.seed(123)
  d_s <- d %>% group_by(Banda) %>% slice_sample(n = n_max) %>% ungroup() %>%
    mutate(Banda = factor(Banda, levels = equiv$Banda))
  ggplot(d_s, aes(S2, L8)) +
    geom_point(alpha = 0.15, size = 0.6) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    geom_smooth(method = "lm", se = FALSE, colour = "#D55E00", linewidth = 0.6) +
    facet_wrap(~ Banda, scales = "free") +
    labs(title = titulo, x = "Sentinel-2 (reamostrado a 30 m)", y = "Landsat 8") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"),
          strip.text = element_text(face = "bold"))
}

############################################
## 3) PREGUNTA 1 — escala de cuenca
############################################
d_cuenca   <- pares_df(par_sens)
met_cuenca <- metricas(d_cuenca)
print(met_cuenca)
write.csv(met_cuenca, file.path(dir_out, "p1_metricas_cuenca.csv"), row.names = FALSE)

g1 <- disp_plot(d_cuenca, "Sentinel-2 vs Landsat 8 — cuenca Aguas de Ramón")
print(g1)
ggsave(file.path(dir_fig, "p1_dispersion_cuenca.png"), g1, width = 10, height = 7, dpi = 300)

## Efecto de la resolución espacial sobre la distribución (sin remuestrear)
# Estadístico D de Kolmogorov-Smirnov: 0 = distribuciones iguales, 1 = totalmente diferentes.
# Usar D como tamaño de efecto; con miles de píxeles el valor p es siempre ~0.
s2_nat <- as.data.frame(mask(s2b, cuenca), na.rm = TRUE)
l8_nat <- as.data.frame(mask(l8b, cuenca), na.rm = TRUE)
set.seed(123)
ks_tab <- bind_rows(lapply(equiv$Banda, function(b) {
  a  <- sample(s2_nat[[paste0("S2_", b)]], min(5000, nrow(s2_nat)))
  bb <- sample(l8_nat[[paste0("L8_", b)]], min(5000, nrow(l8_nat)))
  data.frame(Banda = b,
             Mediana_S2_10m = median(a), Mediana_L8_30m = median(bb),
             DE_S2_10m = sd(a), DE_L8_30m = sd(bb),
             D_KS = unname(suppressWarnings(ks.test(a, bb))$statistic))
})) %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
print(ks_tab)
write.csv(ks_tab, file.path(dir_out, "p1_distribuciones_ks.csv"), row.names = FALSE)

############################################
## 4) PREGUNTA 2 — solo quillay (QS) y peumo (CA)
############################################
veg   <- vect(st_make_valid(st_as_sf(vect(here("data", "raw", "shapes", "veg_arborea_aguas_de_ramon.shp")))))
veg_c <- terra::intersect(veg, cuenca)   # terra:: explícito, porque dplyr tiene otro intersect()
table(veg_c$ID_ESP1)   # revisar códigos y número de polígonos

especies <- c("QS", "CA")
d_esp <- bind_rows(lapply(especies, function(e) {
  pares_df(mask(par_sens, veg_c[veg_c$ID_ESP1 == e, ])) %>% mutate(Especie = e)
}))

met_esp <- d_esp %>%
  group_by(Especie) %>%
  group_modify(~ metricas(.x)) %>%
  ungroup()
print(met_esp)
write.csv(met_esp, file.path(dir_out, "p2_metricas_qs_ca.csv"), row.names = FALSE)

g2 <- disp_plot(d_esp, "Sentinel-2 vs Landsat 8 — polígonos de QS y CA") +
  aes(colour = Especie) + labs(colour = "Especie")
print(g2)
ggsave(file.path(dir_fig, "p2_dispersion_qs_ca.png"), g2, width = 10, height = 7, dpi = 300)

############################################
## 5) PREGUNTA 3 — NDVI y NDWI por especie (pruebas estadísticas)
############################################
# Elegir UN sensor. Se sugiere Sentinel: 10 m da más píxeles por polígono.
img <- s2; nir <- "B8"; red <- "B4"; swir1 <- "B11"
# img <- l8; nir <- "B5"; red <- "B4"; swir1 <- "B6"

img_c <- mask(img, cuenca)
ndvi  <- (img_c[[nir]] - img_c[[red]])   / (img_c[[nir]] + img_c[[red]])
ndwi  <- (img_c[[nir]] - img_c[[swir1]]) / (img_c[[nir]] + img_c[[swir1]])   # Gao (1996)
idx   <- c(ndvi, ndwi); names(idx) <- c("NDVI", "NDWI")

# Unidad muestral = POLÍGONO (media ponderada por área), no el píxel.
# Los píxeles vecinos no son independientes; usar polígonos evita valores p inflados.
pol <- terra::extract(idx, veg_c, fun = mean, na.rm = TRUE, weights = TRUE)
pol$Especie <- veg_c$ID_ESP1[pol$ID]
pol <- pol %>% filter(!is.na(Especie), !is.na(NDVI))

# Mantener especies con al menos 5 polígonos (ajustar si es necesario)
n_pol <- count(pol, Especie); print(n_pol)
pol <- pol %>% filter(Especie %in% n_pol$Especie[n_pol$n >= 5])
write.csv(pol, file.path(dir_out, "p3_indices_por_poligono.csv"), row.names = FALSE)

res_idx <- pol %>%
  group_by(Especie) %>%
  summarise(n = n(),
            NDVI_mediana = median(NDVI), NDVI_P25 = quantile(NDVI, 0.25), NDVI_P75 = quantile(NDVI, 0.75),
            NDWI_mediana = median(NDWI), NDWI_P25 = quantile(NDWI, 0.25), NDWI_P75 = quantile(NDWI, 0.75),
            .groups = "drop") %>%
  mutate(across(where(is.numeric) & !n, ~ round(.x, 3)))
print(res_idx)
write.csv(res_idx, file.path(dir_out, "p3_resumen_indices_especie.csv"), row.names = FALSE)

# Kruskal-Wallis (diferencias entre especies) + épsilon² como tamaño de efecto
for (v in c("NDVI", "NDWI")) {
  kw <- kruskal.test(pol[[v]] ~ factor(pol$Especie))
  eps2 <- unname(kw$statistic) / (nrow(pol) - 1)
  cat("\n====", v, "====\n")
  print(kw)
  cat("epsilon² =", round(eps2, 3), "\n")
  # Comparaciones por pares (Wilcoxon con corrección de Holm)
  print(pairwise.wilcox.test(pol[[v]], pol$Especie, p.adjust.method = "holm"))
}

# Boxplots por especie
g3 <- pol %>%
  pivot_longer(c(NDVI, NDWI), names_to = "Indice", values_to = "Valor") %>%
  ggplot(aes(reorder(Especie, Valor, median), Valor)) +
  geom_boxplot(fill = "#009E73", outlier.size = 0.8) +
  facet_wrap(~ Indice, scales = "free_y") +
  labs(title = "NDVI y NDWI por especie (media por polígono)",
       x = "Especie (ID_ESP1)", y = "Valor del índice") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        strip.text = element_text(face = "bold"))
print(g3)
ggsave(file.path(dir_fig, "p3_boxplot_indices_especie.png"), g3, width = 10, height = 5, dpi = 300)


## Extras: agregación, cobertura y modelos (guardados en archivo)
agg <- bind_rows(lapply(c(1, 3, 5), function(f) {
  p <- if (f == 1) par_sens else aggregate(par_sens, fact = f, fun = "mean", na.rm = TRUE)
  metricas(pares_df(p)) %>% mutate(Pixel_m = 30 * f)
}))
write.csv(agg, file.path(dir_out, "p1_agregacion.csv"), row.names = FALSE)

pol$Uso       <- veg_c$USO[pol$ID]
pol$Cobertura <- factor(veg_c$COBERTURA[pol$ID],
                        levels = c("MUY ABIERTO", "ABIERTO", "SEMIDENSO", "DENSO"))
write.csv(as.data.frame.matrix(table(pol$Especie, pol$Cobertura)),
          file.path(dir_out, "p3_especie_cobertura.csv"))

m  <- lm(NDVI ~ Cobertura + Especie, data = pol)
m2 <- lm(NDWI ~ Cobertura + Especie, data = pol)

sink(file.path(dir_out, "p3_tests_y_modelos.txt"))
for (v in c("NDVI", "NDWI")) {
  cat("\n====", v, "por especie ====\n")
  print(kruskal.test(pol[[v]] ~ factor(pol$Especie)))
  print(pairwise.wilcox.test(pol[[v]], pol$Especie, p.adjust.method = "holm"))
}
print(kruskal.test(NDVI ~ Cobertura, data = pol))
cat("\n==== Modelo NDVI ====\n"); print(drop1(m, test = "F")); print(summary(m))
cat("\n==== Modelo NDWI ====\n"); print(drop1(m2, test = "F")); print(summary(m2))
sink()

png(file.path(dir_fig, "p3_qqplot_modelo_ndvi.png"), width = 1600, height = 1600, res = 300)
plot(m, which = 2)
dev.off()