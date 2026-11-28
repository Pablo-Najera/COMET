# Genera inst/extdata/ejemplo.csv: datos simulados de un estudio ficticio.
# Ejecutar desde la raíz del repositorio: Rscript data-raw/ejemplo.R

set.seed(2026)
n <- 120
grupo <- rep(c("Control", "Tratamiento"), each = n / 2)
sexo <- sample(1:2, n, replace = TRUE, prob = c(.6, .4))   # 1 = Mujer, 2 = Hombre
edad <- round(pmin(pmax(rnorm(n, 21, 2.5), 18), 30))

# Escala de 6 ítems (1-5) que mide un mismo rasgo latente.
rasgo <- rnorm(n)
cargas <- c(.75, .70, .65, .60, .55, .50)
items <- sapply(cargas, function(l) {
  continuo <- l * rasgo + sqrt(1 - l^2) * rnorm(n)
  as.integer(cut(continuo, c(-Inf, -1.2, -.4, .4, 1.2, Inf)))
})
colnames(items) <- paste0("item", 1:6)

ansiedad_pre <- round(50 + 8 * rasgo + rnorm(n, 0, 6), 1)
efecto <- ifelse(grupo == "Tratamiento", -6, -1)
ansiedad_post <- round(ansiedad_pre + efecto + rnorm(n, 0, 5), 1)
satisfaccion <- sample(c("Baja", "Media", "Alta"), n, replace = TRUE, prob = c(.25, .45, .3))
# Seguimiento (generado al final para no alterar las variables anteriores).
ansiedad_seguimiento <- round(ansiedad_post + ifelse(grupo == "Tratamiento", -2, 1) + rnorm(n, 0, 5), 1)

datos <- data.frame(
  id = sprintf("P%03d", seq_len(n)),
  grupo, sexo, edad, ansiedad_pre, ansiedad_post, ansiedad_seguimiento, satisfaccion, items
)
# Algunos valores perdidos, como en datos reales.
datos$ansiedad_post[c(7, 58, 93)] <- NA
datos$ansiedad_seguimiento[c(7, 41, 112)] <- NA
datos$item4[c(15, 101)] <- 9   # 9 = no contesta (perdido definido por el usuario)

dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)
write.csv(datos, "inst/extdata/ejemplo.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
