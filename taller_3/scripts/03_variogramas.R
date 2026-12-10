###############################################################################
# 03_variogramas.R — variogramas de elevación, modelos y anisotropía (Preguntas 1 y 2)
#                    + variograma del NDVI a escala fina (ejercicio de clases)
# Entrada : data/processed/puntos_validados.csv
# Salida  : output/tabla2_modelos.csv, output/tabla_ndvi_fino.csv,
#           figures/fig3_variogramas.png, fig4_direccionales.png, fig7_ndvi_escala_fina.png
###############################################################################

source(here::here("scripts", "funciones.R"))
library(ggplot2); library(gstat)

conj <- definir_conjuntos(leer_validados())
esp  <- a_espacial(conj)
etq_gamma <- expression("Semivarianza " * gamma * "(h) (" * 10^3 ~ m^2 * ")")

# ---- Variogramas omnidireccionales + modelos -------------------------------------
v_omni <- lapply(esp, function(d) variogram(elev ~ 1, d, cutoff = CUTOFF, width = WIDTH))
ajustes <- lapply(names(esp), function(k) ajustar_modelo(v_omni[[k]], MODELOS_ELEV[[k]]))
names(ajustes) <- names(esp)

tabla2 <- apilar(lapply(ajustes, `[[`, "parametros"))
guardar_tabla(tabla2, "tabla2_modelos.csv")
print(tabla2, digits = 4)

vexp <- apilar(lapply(v_omni, function(v) data.frame(dist = v$dist, gamma = v$gamma)))
vmod <- apilar(lapply(ajustes, function(a) variogramLine(a$modelo, maxdist = CUTOFF, n = 200)))
vvar <- apilar(lapply(conj, function(d) data.frame(var = var(d$elev))))
etq  <- data.frame(conjunto = tabla2$conjunto,
                   txt = sprintf("C0 = %.1f  C = %.0f\nA0 = %.0f m", tabla2$nugget / 1000,
                                 tabla2$meseta / 1000, tabla2$rango_practico))

f3 <- ggplot() +
  geom_hline(data = vvar, aes(yintercept = var / 1000), linetype = "dashed", colour = "grey50") +
  geom_line(data = vmod, aes(dist, gamma / 1000), colour = "black") +
  geom_point(data = vexp, aes(dist, gamma / 1000, colour = conjunto), size = 2) +
  geom_text(data = etq, aes(x = CUTOFF, y = 0, label = txt), hjust = 1, vjust = 0, size = 2.4, family = FUENTE) +
  scale_colour_manual(values = COLORES, guide = "none") + facet_wrap(~ conjunto) +
  labs(x = "Distancia h (m)", y = etq_gamma) + tema_taller()
guardar_figura(f3, "fig3_variogramas.png", 7)

# ---- Variogramas direccionales (anisotropía) ---------------------------------------
vdir <- apilar(lapply(esp, function(d) {
  v <- variogram(elev ~ 1, d, cutoff = CUTOFF, width = WIDTH, alpha = DIRECCIONES)
  data.frame(dir = factor(ETQ_DIR[as.character(v$dir.hor)], levels = ETQ_DIR), dist = v$dist, gamma = v$gamma)
}))
f4 <- ggplot(vdir, aes(dist, gamma / 1000, colour = dir, shape = dir)) + geom_line() + geom_point(size = 1.6) +
  scale_colour_manual(values = COLOR_DIR, name = NULL) + scale_shape_manual(values = c(16, 15, 17, 18), name = NULL) +
  facet_wrap(~ conjunto) + labs(x = "Distancia h (m)", y = etq_gamma) + tema_taller()
guardar_figura(f4, "fig4_direccionales.png", 7.5)

# ---- NDVI a escala fina dentro de cada clase ------------------------------------------
clases <- names(MODELOS_NDVI)
v_ndvi <- lapply(esp[clases], function(d) variogram(LC_NDVI_ba ~ 1, d, cutoff = 2000, width = 200))
aj_ndvi <- lapply(clases, function(k) ajustar_modelo(v_ndvi[[k]], MODELOS_NDVI[[k]])); names(aj_ndvi) <- clases
guardar_tabla(apilar(lapply(aj_ndvi, `[[`, "parametros")), "tabla_ndvi_fino.csv")

nexp <- apilar(lapply(v_ndvi, function(v) data.frame(dist = v$dist, gamma = v$gamma)))
nmod <- apilar(lapply(aj_ndvi, function(a) variogramLine(a$modelo, maxdist = 2000, n = 200)))
f7 <- ggplot() + geom_line(data = nmod, aes(dist, gamma * 1000), colour = "black") +
  geom_point(data = nexp, aes(dist, gamma * 1000, colour = conjunto), size = 2) +
  scale_colour_manual(values = COLORES, guide = "none") + facet_wrap(~ conjunto) +
  labs(x = "Distancia h (m)", y = expression("Semivarianza NDVI (" * 10^-3 * ")")) + tema_taller()
guardar_figura(f7, "fig7_ndvi_escala_fina.png", 7)
