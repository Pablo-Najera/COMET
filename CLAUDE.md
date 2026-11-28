# Notas para el desarrollo con Claude

- Proyecto: COMET, programa de análisis estadístico en R/Shiny para docencia
  en Psicología. Responsable: Pablo Nájera (supervisa y especifica; Claude
  programa). Comunicación en español.
- Cada análisis se implementa **siguiendo la especificación de Pablo**; no
  inventar opciones ni salidas. Validar los resultados contra valores de
  referencia (R, Jamovi, SPSS) en `tests/testthat/`.
- Arquitectura y cómo añadir análisis: `dev-docs/modulos.md`.
- Antes de subir cambios: `devtools::document()`, `devtools::test()` y
  `R CMD check` sin avisos. Ejecutar R con `LANG=C.UTF-8`.
- En el código R, caracteres no ASCII en cadenas con escapes `\uXXXX`.
- Trabajar en ramas y abrir pull requests; Pablo decide cuándo se fusionan.
