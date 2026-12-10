###############################################################################
# 04_codispersion.R — variograma cruzado y codispersión NDVI–elevación (Pregunta 3)
# Entrada : data/processed/puntos_validados.csv
# Salida  : output/tabla3_codispersion.csv, output/codispersion_spatialpack.csv,
#           figures/fig5_cruzado_codispersion.png, figures/fig6_codispersion_direccional.png
###############################################################################

source(here::here("scripts", "funciones.R"))
library(ggplot2); library(patchwork)

conj <- definir_conjuntos(leer_validados())
esp  <- a_espacial(conj)

# ---- Omnidireccional ---------------------------------------------------------------
cz <- apilar(lapply(esp, function(d) codispersion(variograma_cruzado(d))))

linea <- function(y, ylab, titulo) ggplot(cz, aes(dist, .data[[y]], colour = conjunto)) +
  geom_hline(yintercept = 0, colour = "grey40") + geom_line() + geom_point(size = 1.6) +
  scale_colour_manual(values = COLORES, name = NULL) + labs(title = titulo, x = "Distancia h (m)", y = ylab) + tema_taller()
f5 <- linea("cruz", "Semivarianza cruzada", "(a) Variograma cruzado NDVI–elevación") +
  (linea("rho", expression("Codispersión " * rho * "(h)"), "(b) Codispersión NDVI–elevación") + ylim(-1, 0.3)) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
guardar_figura(f5, "fig5_cruzado_codispersion.png", 8)

# ---- Por dirección -----------------------------------------------------------------
czd <- apilar(lapply(esp, function(d) {
  vv <- variograma_cruzado(d, alpha = DIRECCIONES)
  do.call(rbind, lapply(DIRECCIONES, function(a)
    cbind(dir = ETQ_DIR[as.character(a)], codispersion(vv[vv$dir.hor == a, ]))))
}))
czd$dir <- factor(czd$dir, levels = ETQ_DIR)

f6 <- ggplot(czd, aes(dist, rho, colour = dir, shape = dir)) + geom_hline(yintercept = 0, colour = "grey40") +
  geom_line() + geom_point(size = 1.6) + ylim(-1, 0.5) +
  scale_colour_manual(values = COLOR_DIR, name = NULL) + scale_shape_manual(values = c(16, 15, 17, 18), name = NULL) +
  facet_wrap(~ conjunto) + labs(x = "Distancia h (m)", y = expression("Codispersión " * rho * "(h)")) + tema_taller()
guardar_figura(f6, "fig6_codispersion_direccional.png", 7.5)

# ---- Tabla 3 -----------------------------------------------------------------------
tabla3 <- do.call(rbind, lapply(names(conj), function(k) {
  s <- subset(cz, conjunto == k); medias <- tapply(subset(czd, conjunto == k)$rho, subset(czd, conjunto == k)$dir, mean)
  data.frame(conjunto = k, pearson = cor(conj[[k]]$LC_NDVI_ba, conj[[k]]$elev),
             rho_primer_lag = s$rho[1], rho_medio = mean(s$rho), rho_max = min(s$rho),
             dist_rho_max = s$dist[which.min(s$rho)],
             dir_mas_fuerte = names(which.min(medias)), rho_medio_dir = min(medias))
}))
guardar_tabla(tabla3, "tabla3_codispersion.csv")
print(tabla3, digits = 3)

# ---- Codispersión con SpatialPack (función usada en el curso; 13 clases de distancia) -------
sp_pack <- apilar(lapply(conj, function(d) {
  z <- SpatialPack::codisp(d$LC_NDVI_ba, d$elev, d[, c("X", "Y")])
  data.frame(limite_superior_m = z$upper.bounds, n_pares = z$card, codispersion = z$coef)
}))
guardar_tabla(sp_pack, "codispersion_spatialpack.csv")
