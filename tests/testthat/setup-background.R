# En las pruebas de la aplicación se calcula en el proceso principal; el
# cálculo en segundo plano se prueba aparte (test-worker.R).
old_background <- options(comet.background = FALSE)
