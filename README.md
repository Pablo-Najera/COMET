# COMET

<img src="inst/app/www/comet-logo.png" alt="COMET" width="260">

**COMET** (*Comillas + Metodología*) es un programa de análisis estadístico y
psicométrico basado en R, pensado para la docencia en el Grado en Psicología.
Funciona como Jamovi o JASP: se cargan los datos, se eligen los análisis en un
menú y los resultados aparecen ordenados, con formato APA y en español o en
inglés.

> **Estado:** en desarrollo (versión 0.0.0.9000). Por ahora están la estructura
> del programa, la importación de datos y un análisis de descriptivos
> provisional para probar el funcionamiento.

## Instalación y uso (desarrollo)

Necesitas R ≥ 4.2 y, recomendado, RStudio.

1. Descarga el repositorio (en GitHub: botón **Code → Download ZIP**, y
   descomprímelo) o clónalo con GitHub Desktop.
2. Abre R en la carpeta del repositorio y ejecuta:

```r
install.packages(c("devtools", "shiny", "bslib", "haven", "readxl", "yaml"))
devtools::load_all()   # carga el código sin instalarlo
run_app()              # abre COMET en el navegador
```

Para instalarlo como paquete: `devtools::install()`, y después
`comet::run_app()`.

Para ejecutar las pruebas automáticas: `devtools::test()`.

## Qué incluye

- **Datos:** hoja tipo hoja de cálculo, con desplazamiento continuo,
  edición directa (escribir sobre una celda, doble clic o Intro), navegación
  con el teclado, copiar y pegar rangos y menú contextual para insertar o
  eliminar casos y variables. Escribir en la columna "+" o en la fila vacía
  final crea variables o casos nuevos.
- **Editor de variables** (panel derecho): nombre, descripción, nivel de
  medida, etiquetas de valores (que fijan el orden de las categorías) y
  valores perdidos definidos por el usuario, como en SPSS. Los datos se
  guardan tal cual; los análisis reciben los perdidos como `NA` y las
  categorías con sus etiquetas.
- **Importación:** CSV/TXT (detecta el separador y la coma decimal), Excel y
  SPSS (conserva etiquetas y perdidos).
- **Análisis:** cinta con Descriptivos, Pruebas t, ANOVA, Regresión,
  Frecuencias y Psicometría, y **buscador** por nombre o término (p. ej.,
  "riesgo relativo" → Frecuencias › Prueba χ² de independencia). Los análisis
  aún no programados aparecen como "Próximamente".
- **Visualización:** menús por propósito (Distribución, Relación,
  Comparación, Composición, Evolución) y asistente "¿Qué gráfico uso?" según
  el tipo de variables (clasificación de data-to-viz.com).
- **Resultados:** documento con tablas en formato APA, coma decimal en
  español, valores p del tipo "< ,001", decimales configurables y sintaxis de
  R equivalente para reproducir cada análisis desde la consola.
- **Paneles redimensionables:** se arrastra el separador (doble clic para
  restablecerlo); el tamaño se recuerda.
- **Módulos:** los análisis pueden añadirse desde paquetes de R externos. Ver
  [dev-docs/modulos.md](dev-docs/modulos.md).

## Estructura del código

| Archivo | Contenido |
|---|---|
| `R/dataset.R`, `R/import.R` | Conjuntos de datos, edición, etiquetas y perdidos, lectura de archivos |
| `R/catalog.R` | Estructura de menús, análisis previstos, palabras clave y asistente de gráficos |
| `R/options.R` | Tipos de opción de los análisis |
| `R/registry.R` | Registro de análisis, módulos externos, `run_analysis()` |
| `R/results.R`, `R/settings.R` | Objetos de resultados, HTML y formato de números |
| `R/analysis_*.R` | Un archivo por análisis |
| `R/app_ui.R`, `R/app_server.R` | Interfaz Shiny |
| `inst/i18n/` | Textos de la interfaz en español e inglés |
| `inst/app/www/` | Estilos, JavaScript (`comet-grid.js`: hoja de datos), logo |
| `inst/app/www/vendor/` | Tabulator y Bootstrap Icons (licencia MIT) |
| `tests/testthat/` | Pruebas automáticas |

## Licencia

GPL-3. © Pablo Nájera, Universidad Pontificia Comillas.

Incluye [Tabulator](https://tabulator.info) y
[Bootstrap Icons](https://icons.getbootstrap.com), ambos con licencia MIT
(ver `inst/app/www/vendor/`).
