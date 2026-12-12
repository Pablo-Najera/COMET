# Genera inst/extdata/ejemplo.csv: datos simulados de un estudio ficticio.
# Ejecutar desde la raíz del repositorio: Rscript data-raw/ejemplo.R

set.seed(2026)
n <- 120
grupo <- rep(c("Control", "Tratamiento"), each = n / 2)
sexo <- sample(1:2, n, replace = TRUE, prob = c(.6, .4))   # 1 = Mujer, 2 = Hombre
edad <- round(pmin(pmax(rnorm(n, 21, 2.5), 18), 30))

# Escala de ansiedad: 6 ítems (1-5) que miden un mismo rasgo latente.
rasgo <- rnorm(n)
cargas <- c(.75, .70, .65, .60, .55, .50)
items <- sapply(cargas, function(l) {
  continuo <- l * rasgo + sqrt(1 - l^2) * rnorm(n)
  as.integer(cut(continuo, c(-Inf, -1.2, -.4, .4, 1.2, Inf)))
})
colnames(items) <- paste0("ans", 1:6)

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
datos$ans4[c(15, 101)] <- 9   # 9 = no contesta (perdido definido por el usuario)

# Cuestionario de afrontamiento: 12 ítems (1-5) con tres dimensiones.
# A propósito, sin ajuste perfecto, para que se vean las cargas cruzadas y los
# índices de ajuste en el análisis factorial:
#   Apoyo social (apo1-apo4), Resolución de problemas (pro1-pro4) y
#   Evitación (evi1-evi4); cargas de ,55 a ,80.
#   Correlaciones: apoyo-resolución ,40; apoyo-evitación -,10;
#   resolución-evitación -,30. La evitación se relaciona con la ansiedad
#   previa (r ≈ ,35).
#   Cargas cruzadas: apo4 en resolución (,35); evi3 en resolución (-,30).
#   Correlación entre los errores de evi1 y evi3 (,30).
#   Un valor perdido en pro3.
set.seed(20261201)
d <- datos
n <- nrow(d)
z_anx <- as.numeric(scale(d$ansiedad_pre))
Phi <- matrix(c(1, .40, -.10, .40, 1, -.30, -.10, -.30, 1), 3)
Fs <- MASS::mvrnorm(n, rep(0, 3), Phi)
# Evitación relacionada con la ansiedad previa, manteniendo su varianza.
Fs[, 3] <- .35 * z_anx + sqrt(1 - .35^2) * as.numeric(scale(Fs[, 3]))
L <- matrix(0, 12, 3)
L[1:4, 1] <- c(.75, .70, .80, .55); L[5:8, 2] <- c(.70, .75, .60, .80); L[9:12, 3] <- c(.65, .70, .60, .75)
L[4, 2] <- .35; L[11, 2] <- -.30
uniq <- 1 - rowSums((L %*% Phi) * L)
E <- matrix(rnorm(n * 12), n) %*% diag(sqrt(pmax(uniq, .1)))
r_err <- .30
E[, 11] <- r_err * E[, 9] / sqrt(uniq[9]) * sqrt(uniq[11]) + sqrt(1 - r_err^2) * E[, 11]
Y <- Fs %*% t(L) + E
cuts <- c(-1.4, -.5, .4, 1.3)
X <- apply(Y, 2, function(y) findInterval(y + stats::rnorm(1, 0, .15), cuts) + 1L)
colnames(X) <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
X[sample(n, 1), "pro3"] <- NA
datos <- cbind(d, X)

# Escala de bienestar: 12 ítems (1-5) con estructura bifactor, para probar los
# modelos bifactor y de segundo orden del análisis factorial:
#   un factor general (bienestar) y tres específicos ortogonales: emocional
#   (bie_emo1-bie_emo4), social (bie_soc1-bie_soc4) y psicológico
#   (bie_psi1-bie_psi4). Cargas generales de ,55 a ,70 y específicas de ,35 a
#   ,50. El factor general se relaciona con la ansiedad previa (r ≈ -,40).
#   Un valor perdido en bie_soc2.
set.seed(20261212)
n <- nrow(datos)
z_anx <- as.numeric(scale(datos$ansiedad_pre))
G <- -.40 * z_anx + sqrt(1 - .40^2) * rnorm(n)
S <- matrix(rnorm(n * 3), n)
lg <- c(.70, .65, .60, .70, .65, .60, .70, .55, .60, .65, .55, .70)
ls <- c(.45, .50, .40, .35, .50, .40, .45, .45, .40, .45, .50, .35)
sp <- rep(1:3, each = 4)
Y <- sapply(1:12, function(j) lg[j] * G + ls[j] * S[, sp[j]] + sqrt(1 - lg[j]^2 - ls[j]^2) * rnorm(n))
X <- apply(Y, 2, function(y) findInterval(y, cuts) + 1L)
colnames(X) <- c(paste0("bie_emo", 1:4), paste0("bie_soc", 1:4), paste0("bie_psi", 1:4))
X[sample(n, 1), "bie_soc2"] <- NA
datos <- cbind(datos, X)

dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)
write.csv(datos, "inst/extdata/ejemplo.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
