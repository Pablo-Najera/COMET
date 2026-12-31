# COMET

<img src="inst/app/www/comet-logo.png" alt="COMET" width="260">

**COMET** (*Comillas + Metodología*) es un programa de análisis estadístico y
psicométrico con menús, construido sobre R. Está pensado para la investigación
en cualquier disciplina, y también lo pueden usar estudiantes.
Funciona como jamovi o JASP: se cargan los datos, se eligen los análisis en
los menús y los resultados aparecen ordenados, en formato APA y en español o
en inglés.

Desarrollado por el Grupo en Modelado Estadístico para la Ciencia Cognitiva
(MECC), Departamento de Psicología, Universidad Pontificia Comillas.

> **Estado:** versión 0.2.9, para pruebas con usuarios.

## Qué incluye

- **Datos:** hoja de datos con edición directa, etiquetas de valores y
  perdidos definidos por el usuario (como en SPSS), importación de CSV, Excel
  y SPSS, y las ventanas Calcular, Transformar, Filtrar, Segmentar, Ponderar,
  Reestructurar (de ancho a largo y al revés) y Combinar.
- **Análisis:** descriptivos, pruebas *t*, ANOVA, MANOVA, correlación,
  regresión lineal y logística, modelos mixtos (multinivel: varios niveles,
  agrupaciones cruzadas y variables continuas, binarias, recuentos,
  proporciones y tiempos), frecuencias y psicometría (análisis de ítems y
  escalas, dimensionalidad, análisis factorial exploratorio, confirmatorio,
  regularizado y bifactor, invarianza de medida, baremos y acuerdo entre
  jueces) y modelos de ecuaciones estructurales (SEM: análisis de rutas,
  mediación y moderación (también por variables categóricas), interacciones latentes y multigrupo, con un
  diagrama interactivo).
- **Visualización:** 20 gráficos por propósito, con un estilo común
  configurable.
- **Módulo QUALIA**, de análisis cualitativo, con su propia ventana y su propio
  manual: documentos, codificación, libro y mapa de códigos, memos, matriz de
  resúmenes, seudonimización y resultados, con paso de la información a la hoja
  de datos.
- **Resultados:** tablas, figuras, notas y referencias en formato APA (por
  defecto), AMA o Chicago; informe; los paquetes de R usados en cada análisis,
  con su cita; y la sintaxis de R de cada análisis. Se exportan a Word (tablas
  editables), PDF o página web.
- **Asistentes:** «¿Qué análisis hago?» y «¿Qué gráfico uso?».
- **Interfaz** en español o inglés, con tema claro u oscuro.
- **Manual** completo dentro del programa, en español y en inglés (y en PDF).

## Instalación

Instaladores con R y todos los paquetes incluidos, sin tocar el R que ya se
tenga:

- **Windows** (10 u 11): `COMET-<versión>-windows.exe`. No está firmado: si
  Windows avisa, «Más información» → «Ejecutar de todas formas».
- **macOS** con Apple Silicon (M1 o posterior) y macOS 14 (Sonoma) o posterior:
  `COMET-<versión>-macos-arm64.dmg`; se abre y se arrastra COMET a
  Aplicaciones. No está firmado por Apple: la primera vez,
  Ajustes del Sistema → Privacidad y seguridad → «Abrir igualmente».

Como paquete de R (R ≥ 4.4):

```r
# install.packages("remotes")
remotes::install_github("Pablo-Najera/COMET")
comet::run_app()
```

Para desarrollar: `devtools::load_all()` y `run_app()`; las pruebas, con
`devtools::test()`. La arquitectura y cómo añadir análisis están en
[dev-docs/modulos.md](dev-docs/modulos.md).

## Informar de un problema

En el programa: menú **Archivo → Acerca de COMET → Informar de un problema**
(se abre una incidencia con la versión de COMET, el sistema operativo y la
versión de R ya escritos). También directamente en
[Issues](https://github.com/Pablo-Najera/COMET/issues). No adjuntes datos
confidenciales.

## Cómo citar COMET

Nájera, P. (2026). *COMET* (Version 0.2.9) [Computer software].
https://github.com/Pablo-Najera/COMET

Cita también los procedimientos y los paquetes de R que uses: con «Mostrar el
informe APA», cada análisis da sus referencias.

## Desarrollo con ayuda de IA

El código se ha desarrollado con la ayuda de Claude (Anthropic), un asistente
de IA, bajo la dirección y supervisión de los autores. Los resultados se
validan frente a R, jamovi y JASP (`tests/testthat/`).

## Licencia

COMET es software libre bajo la [Licencia Pública General Affero de GNU,
versión 3 o posterior](LICENSE) (AGPL-3). © Pablo Nájera, Universidad
Pontificia Comillas.

Incluye componentes de terceros con sus propias licencias (en
`inst/app/www/vendor/` y en la ventana «Acerca de COMET»): Tabulator,
Bootstrap Icons y Phosphor Icons (MIT), y las letras IBM Plex Sans, Source
Serif 4, Source Sans 3 y Atkinson Hyperlegible (SIL OFL 1.1). El programa instalado
usa Electron (MIT), con Chromium y Node.js. El método
*comparison data* es una adaptación del código publicado por Ruscio y Roche
(2012).
