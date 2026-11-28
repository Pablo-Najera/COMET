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
install.packages(c("devtools", "shiny", "bslib", "DT", "haven", "readxl", "yaml"))
devtools::load_all()   # carga el código sin instalarlo
run_app()              # abre COMET en el navegador
```

Para instalarlo como paquete: `devtools::install()`, y después
`comet::run_app()`.

Para ejecutar las pruebas automáticas: `devtools::test()`.

## Qué incluye

- **Datos:** CSV/TXT (detecta el separador y la coma decimal), Excel y SPSS
  (conserva etiquetas). Tipos de medida: continua, ordinal, nominal e
  identificador, modificables desde la vista de datos.
- **Análisis:** menús por bloques (Exploración, Pruebas T, ANOVA, Correlación y
  regresión, Frecuencias, Análisis factorial, Fiabilidad). Los paneles de
  opciones se generan a partir de la declaración de cada análisis.
- **Resultados:** tablas con formato APA, coma decimal en español, valores p
  del tipo "< ,001", decimales configurables y sintaxis de R equivalente para
  reproducir cada análisis desde la consola.
- **Módulos:** los análisis pueden añadirse desde paquetes de R externos. Ver
  [dev-docs/modulos.md](dev-docs/modulos.md).

## Estructura del código

| Archivo | Contenido |
|---|---|
| `R/dataset.R`, `R/import.R` | Conjuntos de datos, tipos de medida, lectura de archivos |
| `R/options.R` | Tipos de opción de los análisis |
| `R/registry.R` | Registro de análisis, módulos externos, `run_analysis()` |
| `R/results.R`, `R/settings.R` | Objetos de resultados, HTML y formato de números |
| `R/analysis_*.R` | Un archivo por análisis |
| `R/app_ui.R`, `R/app_server.R` | Interfaz Shiny |
| `inst/i18n/` | Textos de la interfaz en español e inglés |
| `inst/app/www/` | Estilos, JavaScript, logo |
| `tests/testthat/` | Pruebas automáticas |

## Licencia

GPL-3. © Pablo Nájera, Universidad Pontificia Comillas.
