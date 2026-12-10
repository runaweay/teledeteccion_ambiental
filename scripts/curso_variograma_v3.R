rm(list=ls())

######################################################
# Heterogeneidad espacial de proceso espacial continuo
# Script del curso AGR-3019 "Variogram+code+R+RMSE V 3.R" (Dr. Marcelo D. Miranda),
# adaptado para el Taller 3. Analiza UN conjunto por vez (ver CONFIGURACIÓN).
# El flujo completo y las figuras del informe están en scripts/00_ejecutar_todo.R
# Cambios respecto del original:
#   (1) se lee la tabla puntos_aleat al inicio;
#   (2) un bloque de CONFIGURACIÓN para elegir conjunto (Todos / Clase 2 / Clase 5);
#   (3) valores iniciales del modelo ajustados a mano para cada conjunto;
#   (4) RMSE calculado en las distancias del variograma experimental.
######################################################

# Verificar e instalar paquetes necesarios
required_packages <- c("gstat", "sp", "gdata", "ggplot2", "pastecs", "readxl", "Metrics", "SpatialPack", "here")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

# Lectura de datos
# Rutas relativas al proyecto con here() (no se usa setwd)
puntos_aleat <- as.data.frame(read_excel(here("data", "raw", "puntos_aleat.xlsx")))   # (1) se lee la tabla

######################################################
# CONFIGURACIÓN — cambiar SOLO esta línea y correr todo de nuevo
######################################################
clase <- 2          # 2 = Clase 2 (NDVI bajo) | 5 = Clase 5 (NDVI alto) | NA = Todos los puntos

data.img <- puntos_aleat
data.img <- na.omit(data.img)
if (!is.na(clase)) data.img <- subset(data.img, LC_NDVI_cl == clase) # Selección de clase de NDVI
nombre <- ifelse(is.na(clase), "Todos", paste("Clase", clase))
summary(data.img$elev)
summary(data.img$LC_NDVI_ba)
# Lista de variables
names(data.img)

# Listar objetos y su estructura
ls()
str(data.img)

##########################################
# Comandos básicos para análisis espacial
##########################################

# Crear objeto espacial explícito
class(data.img)
coordinates(data.img) <- c("X", "Y")
str(data.img)

# Graficar mapa con localización x e y
par(family = "Arial")
plot(data.img, asp = 1, pch = 1, main = paste("Puntos -", nombre))

# Comandos básicos para análisis estadístico exploratorio
base_stat <- stat.desc(as.data.frame(data.img)[, c("elev", "LC_NDVI_ba")], norm = TRUE)
base_stat

############################################
# Análisis de dependencia espacial (ELEVACIÓN)
############################################

# Cálculo de número de pares
n <- length(data.img$elev)
npair <- n*(n-1)/2
npair

# Distancia máxima entre puntos (para elegir la extensión)
max(spDists(data.img))

# Extensión (cutoff) = 2/3 de la distancia máxima ; grano (width) = 1/10 del cutoff
CUT <- 8500
W   <- 850

# Variograma direccional (para ver anisotropía: 0 = N-S, 45 = NE-SO, 90 = E-O, 135 = NO-SE)
v.dir <- variogram(elev ~ 1, data.img, cutoff = CUT, width = W, alpha = c(0, 45, 90, 135))
print(plot(v.dir, plot.numbers = FALSE, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("Elevación", nombre, "- direccional")))

# Variograma omnidireccional (es el que se usa para AJUSTAR el modelo)
v.img <- variogram(elev ~ 1, data.img, cutoff = CUT, width = W)
print(plot(v.img, plot.numbers = TRUE, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("Elevación", nombre)))
v.img
gamma.img <- v.img[3] #extrae la semivarianza
dist.img <- v.img[2] #extrae las distancias

# Mostrar modelos de variograma
print(show.vgms())

######################################################
# Ajuste del modelo de variograma (a mano)
# Cómo leer el gráfico para elegir los valores:
#   nugget = dónde la curva "corta" el eje Y (distancia 0)
#   psill  = altura donde la curva se aplana MENOS el nugget
#   range  = distancia a la que la curva se aplana
#   model  = forma: "Sph" sube recto y se aplana; "Gau" tiene forma de S; "Exp" se aplana lento
# Los valores de abajo ya están afinados para cada conjunto.
######################################################
if (is.na(clase)) {            # TODOS: sube casi recto y no termina de aplanarse
  vm.img <- vgm(psill = 147000, model = "Sph", range = 9000, nugget = 0)
} else if (clase == 2) {       # CLASE 2: forma de S, se aplana ~6-7 km
  vm.img <- vgm(psill = 166000, model = "Gau", range = 4200, nugget = 7800)
} else if (clase == 5) {       # CLASE 5: se aplana claramente a ~4,5-5 km
  vm.img <- vgm(psill = 41000, model = "Sph", range = 4800, nugget = 100)
}
print(plot(v.img, pl = FALSE, model = vm.img, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("Modelo inicial -", nombre)))

# Ajuste automático de modelos de variograma (afina los valores puestos a mano)
vmf.img <- fit.variogram(v.img, vm.img)
print(plot(v.img, pl = FALSE, model = vmf.img, xlab = "Distancia (m)", ylab = "Semivarianza",
           main = paste("Variograma elevación", nombre)))
vmf.img # mostrar modelo  -> nugget = psill de la fila "Nug"; meseta = suma de psill; rango = range

# Rango práctico: Sph = range ; Exp = 3*range ; Gau = sqrt(3)*range
factor <- c(Sph = 1, Exp = 3, Gau = sqrt(3))[as.character(vmf.img$model[2])]
vmf.img$range[2] * factor


#########################################
# Cálculo de RMSE de modelo de variograma
#########################################

library(Metrics)

# Encuentra valores observados del modelo de variograma
obs <- v.img$gamma

# Buscar valores estimados de variograma
# (original) est <- variogramLine(vmf.img, tail(attributes(v.img)$boundaries, n = 1), length(obs))$gamma
# La línea original evalúa el modelo en distancias equiespaciadas, no en las del variograma.
# Se corrige para comparar en las MISMAS distancias:
est <- variogramLine(vmf.img, dist_vector = v.img$dist)$gamma

# Métricas
cor(obs, est) # calcula correlación entre observados y estimados
rmse(obs, est) # calcula error cuadrático medio entre observados y estimados

# (Opcional) comparar los 3 modelos con el mismo punto de partida
for (m in c("Sph", "Exp", "Gau")) {
  f <- fit.variogram(v.img, vgm(sum(vm.img$psill), m, vm.img$range[2], vm.img$psill[1]))
  e <- variogramLine(f, dist_vector = v.img$dist)$gamma
  cat(m, " nugget =", round(f$psill[1]), " meseta =", round(sum(f$psill)), " range =", round(f$range[2]),
      " r =", round(cor(obs, e), 3), " RMSE =", round(rmse(obs, e)), "\n")
}

####################################################
# Cálculo de variograma cruzado usando objetos gstat
####################################################

# Creación de objeto gstat para modelo de variograma
g = gstat(NULL, "LC_NDVI_ba", LC_NDVI_ba ~ 1, data.img)
g = gstat(g, "elev", elev ~ 1, data.img)

v = variogram(g, cutoff = CUT, width = W, map = FALSE) # misma extensión y grano que arriba
print(plot(v, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("Variogramas simples y cruzado -", nombre)))

# Modelo lineal de corregionalización (un modelo común para NDVI, elev y el cruzado)
g = gstat(g, model = vmf.img, fill.all = TRUE) # parte de la forma del modelo de elevación
g.fit = fit.lmc(v, g) # ajuste de modelos
print(plot(v, g.fit, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("Modelo lineal de corregionalización -", nombre))) # gráfica de variogramas y modelos

v # mostrar datos de variogramas (id "LC_NDVI_ba.elev" = cruzado)
g.fit # mostrar modelos de variogramas

# Variograma cruzado por dirección
v.cdir = variogram(g, cutoff = CUT, width = W, alpha = c(0, 45, 90, 135))
print(plot(v.cdir, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("Variogramas por dirección -", nombre)))

###########################################
# Cálculo de coeficiente de codispersión
###########################################

library(SpatialPack)

# Volver a leer la tabla, pues data.img se convirtió en "SpatialPointsDataFrame".
data.img2 <- read_excel(here("data", "raw", "puntos_aleat.xlsx"))
data.img2 <- na.omit(data.img2)
if (!is.na(clase)) data.img2 <- subset(data.img2, LC_NDVI_cl == clase)   # MISMO conjunto que arriba

# Definición de variables a calcular
x <- data.img2$LC_NDVI_ba
y <- data.img2$elev

# Extracción de coordenadas desde el set de datos
coords <- data.img2[, 2:3]

# Calcular el coeficiente de codispersión
z <- codisp(x, y, coords)
data.frame(limite_superior_m = z$upper.bounds, n_pares = z$card, codispersion = round(z$coef, 4))
par(family = "Arial")
plot(z$upper.bounds, z$coef, type = "b", pch = 16, ylim = c(-1, 1),
     xlab = "Distancia (m)", ylab = "Coeficiente de codispersión",
     main = paste("Codispersión NDVI-elevación -", nombre))
abline(h = 0, col = "grey50")

# Codispersión con los mismos intervalos (850 m) y por dirección, a partir de los variogramas
codisp_v <- function(vv) {
  data.frame(dist = vv$dist[vv$id == "LC_NDVI_ba.elev"],
             rho  = vv$gamma[vv$id == "LC_NDVI_ba.elev"] /
                    sqrt(vv$gamma[vv$id == "LC_NDVI_ba"] * vv$gamma[vv$id == "elev"]))
}
codisp_v(v)
lapply(c(0, 45, 90, 135), function(a) cbind(dir = a, codisp_v(v.cdir[v.cdir$dir.hor == a, ])))

# Correlación de Pearson (asociación NO espacial, para comparar)
cor(x, y)

############################################
# (Extra, como en clase) Variograma del NDVI a escala fina
############################################
v.ndvi <- variogram(LC_NDVI_ba ~ 1, data.img, cutoff = 2000, width = 200)
if (is.na(clase)) vm.ndvi <- vgm(psill = 0.01, model = "Sph", range = 1500, nugget = 0.005)
if (!is.na(clase) && clase == 2) vm.ndvi <- vgm(psill = 0.00123, model = "Sph", range = 530, nugget = 0.00011)
if (!is.na(clase) && clase == 5) vm.ndvi <- vgm(psill = 0.00041, model = "Sph", range = 420, nugget = 0.00046)
vmf.ndvi <- fit.variogram(v.ndvi, vm.ndvi)
print(plot(v.ndvi, pl = FALSE, model = vmf.ndvi, xlab = "Distancia (m)", ylab = "Semivarianza", main = paste("NDVI", nombre, "- escala fina")))
vmf.ndvi
