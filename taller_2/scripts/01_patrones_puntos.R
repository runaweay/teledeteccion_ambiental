rm(list = ls()); invisible(gc())

# Taller 2 - Analisis espacial de patrones de puntos
# AGR-3019 Teledeteccion Ambiental
# Basado en el script del curso (K y L de Ripley 2026)

library(readxl)
library(spatstat)

set.seed(2026) # para que las simulaciones den lo mismo cada vez

#########################
# Leer datos
#########################

library(here)  # rutas relativas al proyecto (taller_2.Rproj); sin setwd()
arboles <- read.csv(here("data", "processed", "puntos_arboles_validados.csv"))  # generado por 00_validacion.R

# Grupos de NDVI Sentinel-2 segun percentiles 33 y 66
p <- quantile(arboles$Sentinel_N, c(1/3, 2/3))
p
arboles$grupo <- ifelse(arboles$Sentinel_N < p[1], "2a",
                 ifelse(arboles$Sentinel_N < p[2], "2b", "2c"))
table(arboles$grupo)

#########################
# Ventana de analisis (la misma para todos los conjuntos)
#########################

pol <- list(x = c(360342, 360354, 360354, 360354, 360350, 360334, 360318, 360306, 360293, 360282, 360280, 360274, 360266, 360256, 360251, 360250, 360253, 360256, 360265, 360271, 360303, 360335, 360375, 360397, 360435, 360452, 360476, 360496, 360503, 360513, 360532, 360549, 360567, 360587, 360599, 360607, 360613, 360616, 360613, 360613, 360608, 360603, 360608, 360618, 360616, 360608, 360609, 360610, 360602, 360602, 360594, 360584, 360566, 360552, 360535, 360518, 360506, 360493, 360472, 360467, 360448, 360430, 360422, 360400, 360387, 360371, 360359, 360349),
            y = c(6299470, 6299425, 6299406, 6299394, 6299381, 6299352, 6299328, 6299305, 6299277, 6299247, 6299236, 6299223, 6299207, 6299196, 6299188, 6299180, 6299165, 6299149, 6299133, 6299129, 6299127, 6299125, 6299129, 6299130, 6299129, 6299132, 6299140, 6299148, 6299153, 6299164, 6299176, 6299185, 6299191, 6299199, 6299209, 6299219, 6299230, 6299251, 6299267, 6299285, 6299298, 6299310, 6299329, 6299342, 6299351, 6299363, 6299375, 6299395, 6299413, 6299430, 6299448, 6299460, 6299473, 6299476, 6299483, 6299488, 6299487, 6299481, 6299481, 6299486, 6299492, 6299493, 6299489, 6299481, 6299481, 6299480, 6299480, 6299480))
Z <- owin(poly = pol)
area.owin(Z) # area en m2

#########################
# Funcion que hace todos los analisis para un conjunto de arboles
#########################

analizar <- function(t, nombre) {

  xw <- ppp(as.numeric(t$x), as.numeric(t$y), window = Z)
  unitname(xw) <- c("meter", "meters")
  print(summary(xw)) # intensidad promedio (arboles por m2)

  # Cuadrantes 5x5
  Q <- quadratcount(xw, nx = 5, ny = 5)
  plot(xw, main = paste("Cuadrantes -", nombre), cex = 0.4)
  plot(Q, add = TRUE, cex = 0.9, col = "red")

  # Densidad Kernel (sigma = 10 m, como en el script del curso)
  dpoint <- density(xw, 10)
  plot(dpoint * 10000, main = paste("Kernel (arboles/ha) -", nombre))
  plot(xw, add = TRUE, cex = 0.3)

  # Test de aleatoriedad (CSR) por cuadrantes 3x3
  M <- quadrat.test(xw, nx = 3, ny = 3)
  print(M)

  # Distancia media al vecino mas cercano
  print(mean(nndist(xw)))

  # Indice de Morisita (con el marco rectangular, como en el script del curso)
  x <- ppp(as.numeric(t$x), as.numeric(t$y), c(360263, 360612), c(6299131, 6299488))
  miplot(x, main = paste("Morisita -", nombre))

  # L de Ripley vs CSR (100 simulaciones)
  El <- envelope(xw, Lest, nsim = 100, correction = "isotropic")
  plot(El, . - r ~ r, xlim = c(0, 60), main = paste("L(r) - r vs CSR -", nombre))

  # L inhomogenea: compara contra un modelo aleatorio que respeta
  # los cambios de densidad en la ladera (sigma = 40 m)
  lam <- density(xw, 40)
  # cada simulacion se genera con la densidad 'lam' y se devuelve a la ventana Z
  # (si no, la ventana queda como mascara de pixeles y la correccion isotropica falla)
  simular <- function() {
    Y <- rpoispp(lam)
    ok <- inside.owin(Y$x, Y$y, Z)
    ppp(Y$x[ok], Y$y[ok], window = Z)
  }
  Eli <- envelope(xw, Linhom, nsim = 100, sigma = 40,
                  simulate = expression(simular()),
                  correction = "isotropic")
  plot(Eli, . - r ~ r, xlim = c(0, 60), main = paste("L inhom. -", nombre))

  invisible(list(xw = xw, El = El, Eli = Eli))
}

#########################
# Pregunta 1: Grupo 1 = todos los arboles
#########################
tot <- analizar(arboles, "Grupo 1 (todos)")

#########################
# Pregunta 2: Grupo 2 = subgrupos por percentil de NDVI (2a, 2b, 2c)
#########################
g1 <- analizar(subset(arboles, grupo == "2a"), "Grupo 2a")
g2 <- analizar(subset(arboles, grupo == "2b"), "Grupo 2b")
g3 <- analizar(subset(arboles, grupo == "2c"), "Grupo 2c")

# Comparacion entre subgrupos: las 4 curvas L(r) - r en el mismo grafico
# (miro a partir de que distancia las curvas se separan)
r <- 0:60
L1  <- Lest(tot$xw, correction = "isotropic", r = r)$iso - r
L2a <- Lest(g1$xw,  correction = "isotropic", r = r)$iso - r
L2b <- Lest(g2$xw,  correction = "isotropic", r = r)$iso - r
L2c <- Lest(g3$xw,  correction = "isotropic", r = r)$iso - r
png(here("figures", "fig6_curvas_l.png"), width = 5, height = 4, units = "in", res = 300)
plot(r, L2c, type = "l", lwd = 2, col = "darkgreen",
     ylim = range(c(L1, L2a, L2b, L2c)), xlab = "r (m)", ylab = "L(r) - r (m)",
     main = "Comparacion de las curvas L")
lines(r, L2a, lwd = 2, col = "orange")
lines(r, L2b, lwd = 2, col = "purple")
lines(r, L1,  lwd = 2, col = "black")
abline(h = 0, lty = 2, col = "red")
legend("topleft", legend = c("Grupo 1", "2a", "2b", "2c"),
       col = c("black", "orange", "purple", "darkgreen"), lwd = 2, bty = "n")
dev.off()

#########################
# Pregunta 3: pendiente y elevacion
#########################
# Media, mediana, minimo y maximo de pendiente y elevacion
# Grupo 1 (todos los arboles)
summary(arboles[, c("Pendiente", "MDT", "Sentinel_N")])
# cada subgrupo (2a, 2b, 2c)
aggregate(cbind(Pendiente, MDT, Sentinel_N) ~ grupo, data = arboles, FUN = mean)
aggregate(cbind(Pendiente, MDT) ~ grupo, data = arboles, FUN = median)
aggregate(cbind(Pendiente, MDT) ~ grupo, data = arboles, FUN = range)

# Boxplots: Grupo 1 y subgrupos
png(here("figures", "fig9_pendiente_elevacion.png"), width = 6, height = 3.5, units = "in", res = 300)
par(mfrow = c(1, 2))
boxplot(arboles$Pendiente,
        arboles$Pendiente[arboles$grupo == "2a"],
        arboles$Pendiente[arboles$grupo == "2b"],
        arboles$Pendiente[arboles$grupo == "2c"],
        names = c("Grupo 1", "2a", "2b", "2c"), ylab = "Pendiente (%)")
boxplot(arboles$MDT,
        arboles$MDT[arboles$grupo == "2a"],
        arboles$MDT[arboles$grupo == "2b"],
        arboles$MDT[arboles$grupo == "2c"],
        names = c("Grupo 1", "2a", "2b", "2c"), ylab = "Elevacion (m)")
par(mfrow = c(1, 1))
dev.off()


sd(arboles$Pendiente); sd(arboles$MDT)
aggregate(cbind(Pendiente, MDT) ~ grupo, data = arboles, FUN = sd)

#########################
# Figuras para el informe (los 4 grupos juntos)
#########################
grupos <- list("Grupo 1" = tot, "2a" = g1, "2b" = g2, "2c" = g3)
cores  <- c("2a" = "#d95f02", "2b" = "#7570b3", "2c" = "#1b9e77")

# ---- Figura 1: (a) arboles por subgrupo y (b) cuadrantes 5x5 ----
png(here("figures", "fig2_arboles_cuadrantes.png"), width = 7, height = 3.5, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(1, 1, 2, 1))
plot(Z, main = "(a) Árboles por subgrupo NDVI (Grupo 2)")
points(arboles$x, arboles$y, pch = 16, cex = 0.6, col = cores[arboles$grupo])
legend("bottomright", legend = c("2a: NDVI < p33", "2b: p33 ≤ NDVI < p66", "2c: NDVI ≥ p66"),
       col = cores, pch = 16, bty = "n", cex = 0.8)
Q <- quadratcount(tot$xw, nx = 5, ny = 5)
plot(tot$xw, main = "(b) Conteo por cuadrantes (5 × 5)", cex = 0.4, cols = "grey50")
plot(Q, add = TRUE, col = "darkred", cex = 1)
par(mfrow = c(1, 1))
dev.off()

# ---- Figura 2: Kernel de los 4 grupos, misma escala de color ----
dens <- lapply(grupos, function(g) density(g$xw, 10) * 10000)
zmax <- max(sapply(dens, max))
png(here("figures", "fig3_densidad_kernel.png"), width = 8, height = 2.4, units = "in", res = 300)
par(mfrow = c(1, 4), mar = c(1, 1, 2, 2))
for (n in names(dens)) {
  plot(dens[[n]], main = n, zlim = c(0, zmax), ribbon = (n == "2c"))
  plot(grupos[[n]]$xw, add = TRUE, cex = 0.2)
}
par(mfrow = c(1, 1))
dev.off()

# ---- Figura 3: Indice de Morisita (estilo informe) ----

# 1) Funcion que calcula el indice (misma cuenta que miplot)
morisita <- function(t) {
  X <- ppp(t$x, t$y, c(360263, 360612), c(6299131, 6299488))
  N <- npoints(X)
  a <- min(diff(X$window$xrange), diff(X$window$yrange))
  qmax <- floor(a / mean(nndist(X)))
  diam <- diameter(Frame(X)) / (1:qmax)
  mi <- sapply(1:qmax, function(q) {
    tt <- as.vector(quadratcount(X, q, q))
    q^2 * sum(tt * (tt - 1)) / (N * (N - 1))
  })
  ok <- diam <= a
  data.frame(d = diam[ok], mi = mi[ok])
}

# 2) Calcular para el Grupo 1 y cada subgrupo
m <- list("Grupo 1" = morisita(arboles),
          "2a"      = morisita(subset(arboles, grupo == "2a")),
          "2b"      = morisita(subset(arboles, grupo == "2b")),
          "2c"      = morisita(subset(arboles, grupo == "2c")))

cor <- c("black", "#d95f02", "#7570b3", "#1b9e77")  # mismos colores del informe
pch <- c(16, 15, 17, 18)                             # circulo, cuadrado, triangulo, rombo

# 3) Dibujar y guardar en PNG (300 dpi)
png(here("figures", "fig4_morisita.png"), width = 3.6, height = 2.6, units = "in", res = 300)
par(family = "arial", font.main = 2, font.lab = 2,
    mar = c(3.2, 3.4, 0.6, 0.6), mgp = c(2, 0.6, 0),
    cex = 0.8, las = 1, tcl = -0.3)

ymax <- max(sapply(m, function(x) max(x$mi)))
plot(NA, xlim = c(0, 260), ylim = c(0.8, ymax * 1.05),
     xlab = "Diámetro del cuadrante (m)", ylab = "Índice de Morisita",
     xaxs = "i", bty = "l")
abline(h = 1, lty = 2, col = "grey50")                # 1 = patron aleatorio

for (i in seq_along(m)) {
  lines(m[[i]]$d, m[[i]]$mi, col = cor[i], lwd = 1.2)
  points(m[[i]]$d, m[[i]]$mi, col = cor[i], pch = pch[i], cex = 0.6)
}

legend("topright", legend = names(m), col = cor, pch = pch, lwd = 1.2,
       bty = "n", cex = 0.85)
dev.off()

# ---- Figura 4: curvas L (arriba vs. CSR; abajo vs. Poisson inhomogeneo) ----
png(here("figures", "fig5_funcion_l_envolventes.png"), width = 8, height = 4.5, units = "in", res = 300)
par(mfrow = c(2, 4), mar = c(4, 4, 2, 1))
for (n in names(grupos)) plot(grupos[[n]]$El,  . - r ~ r, xlim = c(0, 60), main = n, legend = FALSE)
for (n in names(grupos)) plot(grupos[[n]]$Eli, . - r ~ r, xlim = c(0, 60), main = paste(n, "(inhom.)"), legend = FALSE)
par(mfrow = c(1, 1))
dev.off()

# Figura 5 = grafico "Comparacion de las curvas L" (arriba, Pregunta 2)
# Figura 6 = boxplots de la Pregunta 3
