# Teledetección Ambiental (AGR-3019) - Talleres

**Autora:** Mariana dos Santos Moreno (@runaweay); **Profesor:** Dr. Marcelo D. Miranda

Portafolio de los tres talleres del curso AGR-3019 Teledetección Ambiental (PUC Chile, 2.º semestre 2026), con imágenes satelitales y datos geoespaciales de la vegetación mediterránea de Chile central.

⚠️ **Los datos, los enunciados y los scripts base del curso no están en este repositorio**, pues fueron entregados por el profesor y no son de mi autoría. Aquí están solo el código, las tablas de resultados, las figuras y los informes que elaboré. ⚠️

> Para ver los resultados, ir al sitio <https://runaweay.github.io/teledeteccion_ambiental/>.
> Allí están el contexto, los métodos, las figuras, las conclusiones y las referencias de cada taller.

## 📂 Contenido

- [Preguntas](#-preguntas)
- [Estructura del repositorio](#-estructura-del-repositorio)
- [Validación de los datos](#-validación-de-los-datos)
- [Reproducibilidad](#-reproducibilidad)
- [Uso de inteligencia artificial](#-uso-de-inteligencia-artificial)
- [Créditos](#-créditos)

## ❓ Preguntas

1. **Taller 1** - Son comparables Sentinel-2 y Landsat 8 en la cuenca Aguas de Ramón, y cómo responden el NDVI y el NDWI de las especies esclerófilas?
2. **Taller 2** - Cómo se distribuyen los árboles en una ladera de exposición norte, y qué papel tienen el NDVI y la topografía?
3. **Taller 3** - A qué distancias se organiza la elevación en el PN La Campana, y cómo se asocia con el NDVI?

## 📁 Estructura del repositorio

```
teledeteccion_ambiental/
├── index.qmd, _quarto.yml   #sitio del curso (Quarto)
├── docs/                    #sitio generado (GitHub Pages)
└── taller_X/
    ├── taller_X.Rproj       #abrir este archivo para trabajar en el taller
    ├── index.qmd            #página del taller en el sitio
    ├── data/                #datos del curso (no incluidos), raw/ crudos y processed/ procesados
    ├── scripts/             #scripts numerados en orden de ejecución
    ├── output/              #tablas de resultados (.csv)
    ├── figures/             #figuras (.png)
    ├── qgis/                #proyecto QGIS (rutas relativas a data/raw)
    ├── informe/             #informe entregado
    └── renv/, renv.lock     #versiones de los paquetes
```

## ✅ Validación de los datos

Antes de cada análisis, un script de validación (`00_validacion.R` en los talleres 1 y 2; `01_validacion.R` en el taller 3) revisa archivos, sistema de coordenadas, columnas, duplicados, rangos de valores y ubicación de los datos. El resultado queda en `output/validacion.csv`, y los datos crudos (`data/raw/`) nunca se modifican, pues los scripts guardan las versiones limpias en `data/processed/`.

## 🔁 Reproducibilidad

Desarrollado con R 4.6.2 y Quarto. Las versiones de los paquetes están en el `renv.lock` de cada taller, y las rutas usan `here()`, sin `setwd()` ni rutas absolutas.

1. Clonar el repositorio y abrir `taller_X/taller_X.Rproj` en RStudio.
2. Pedir los datos al profesor del curso y guardarlos en `taller_X/data/raw/`.
3. Instalar los paquetes con las mismas versiones con `renv::restore()`.
4. Ejecutar los scripts de `scripts/` en orden numérico (en el taller 3, `source("scripts/00_ejecutar_todo.R")`).
5. En la Terminal, desde la carpeta raíz, ejecutar `quarto render` para actualizar el sitio en `docs/`.

## 👾 Uso de inteligencia artificial

Usé Claude (Anthropic) como apoyo en la programación en R, la búsqueda de literatura, la organización del repositorio y la revisión de textos. Revisé todos los análisis, valores y fuentes, y soy responsable del contenido final.

## 🙌 Créditos

- Dr. Marcelo D. Miranda, por el curso, los datos, los enunciados y los scripts base.
- Prof. Sara Acevedo, por las buenas prácticas de organización del curso Visualización de datos medioambientales con R.
- Paleta Okabe-Ito, apta para daltonismo, en las figuras del taller 1.
- Paquetes de R terra, sf, spatstat, gstat, sp, SpatialPack, ggplot2, here y renv; sitio hecho con Quarto.
- Figuras de elaboración propia (@runaweay). Si las usa, por favor cite este repositorio.
