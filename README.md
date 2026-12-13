# Teledetección Ambiental (AGR-3019) - Talleres

Portafolio de los tres talleres del curso AGR-3019 Teledetección Ambiental (PUC Chile, 2.º semestre 2026), a partir de imágenes satelitales y datos geoespaciales de la vegetación mediterránea de Chile central, con comparación de sensores (taller 1), patrones espaciales de árboles (taller 2) y variogramas de elevación y NDVI (taller 3).

📄 **Resultados, contexto y conclusiones de cada taller: <https://runaweay.github.io/teledeteccion_ambiental/>** (sitio generado con Quarto). Para más información, consultar ese HTML.

## Índice

- [Estructura](#estructura)
- [Reproducir los análisis](#reproducir-los-análisis)
- [Datos y validación](#datos-y-validación)
- [Créditos](#créditos)
- [Uso de inteligencia artificial](#uso-de-inteligencia-artificial)

## Estructura {#estructura}

Cada taller es un proyecto de R independiente, con la misma organización:

```         
├── index.qmd · _quarto.yml     #sitio del curso (Quarto)
├── docs/                       #sitio generado (GitHub Pages)
└── taller_X/
    ├── taller_X.Rproj          #abrir este archivo para trabajar en el taller
    ├── index.qmd               #página del taller en el sitio
    ├── data/raw/               #datos crudos del curso (no se modifican)
    ├── data/processed/         #datos procesados por los scripts
    ├── scripts/                #scripts numerados en orden de ejecución
    ├── output/                 #tablas (.csv)
    ├── figures/                #figuras (.png) y fotos/
    ├── qgis/                   #proyecto QGIS (rutas relativas a data/raw)
    └── informe/                #informe entregado
```

## Reproducir los análisis {#reproducir-los-análisis}

1.  Abrir `taller_X/taller_X.Rproj` en RStudio.
2.  Instalar los paquetes con las versiones registradas: `install.packages("renv")` (si no está) y `renv::restore()`.
3.  Ejecutar los scripts de `scripts/` en orden numérico. En el taller 3: `source("scripts/00_ejecutar_todo.R")`.
4.  Actualizar el sitio desde la carpeta raíz con `quarto render`.

Las rutas usan `here()`. No hay `setwd()` ni rutas absolutas.

## Datos y validación {#datos-y-validación}

Todos los datos son reales, fueron entregados en el curso y son imágenes Sentinel-2 y Landsat 8, rásteres de NDVI, puntos georreferenciados y capas vectoriales (límites, drenajes, vegetación). Antes de cada análisis, un script de validación (`00_validacion.R` en los talleres 1 y 2; `01_validacion.R` en el taller 3) revisa archivos, sistema de coordenadas, columnas, duplicados, rangos de valores y ubicación de los datos, y guarda el reporte en `output/validacion.csv`. Las figuras del taller 1 usan la paleta Okabe-Ito, apta para daltonismo.

## Créditos {#créditos}

- Datos, enunciados y scripts base - Dr. Marcelo D. Miranda, curso AGR-3019 Teledetección Ambiental, PUC Chile.
- Organización del repositorio según las buenas prácticas del curso Visualización de Datos con R (Dr. Sara Acevedo).
- Paquetes principales: terra, sf, spatstat, gstat, sp, SpatialPack, ggplot2, here, renv.
- Autora: Mariana dos Santos Moreno ([\@runaweay](https://github.com/runaweay)). Figuras de elaboración propia; si las usa, por favor cite este repositorio.

## Uso de inteligencia artificial {#uso-de-inteligencia-artificial}

Se utilizó Claude (Anthropic) como apoyo en la programación en R, búsqueda de literatura y la organización de este repositorio. Todos los análisis, valores y fuentes fueron verificados por la autora, quien es responsable por el contenido final.
