###############################################################################
# 00_ejecutar_todo.R — ejecuta el análisis completo, en orden
# Uso: abrir taller_3.Rproj y ejecutar  source("scripts/00_ejecutar_todo.R")
###############################################################################

if (file.exists(here::here("renv.lock"))) renv::restore(prompt = FALSE)   # mismas versiones de paquetes (renv.lock)

for (dir in c("output", "figures", file.path("data", "processed"))) dir.create(here::here(dir), showWarnings = FALSE, recursive = TRUE)

scripts <- c("01_validacion.R", "02_exploratorio.R", "03_variogramas.R", "04_codispersion.R")
for (s in scripts) {
  message("Ejecutando ", s)
  source(here::here("scripts", s), local = new.env())
}

# Informe web (Quarto) -> docs/index.html
# quarto::quarto_render()   # o, en la Terminal: quarto render
