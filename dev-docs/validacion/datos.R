# Datos de la validación externa (jamovi, JASP y SPSS): un solo archivo con todo
# lo que necesitan los análisis: grupos de tamaño desigual, perdidos, empates,
# medidas repetidas, categorías, ítems con tres factores y jueces.
# Uso: Rscript dev-docs/validacion/datos.R   (crea datos/validacion.csv y .sav)
#      Rscript dev-docs/validacion/datos.R semilla n decimales salida.csv   (otros datos)
arg <- commandArgs(TRUE); otro <- length(arg) == 4
set.seed(if (otro) as.integer(arg[1]) else 20261224)
n <- if (otro) as.integer(arg[2]) else 150
r2 <- function(x) round(x, if (otro) as.integer(arg[3]) else 2)
d <- data.frame(id = seq_len(n))
d$g2 <- sample(1:2, n, TRUE, c(.45, .55))              # dos grupos
d$g3 <- sample(1:3, n, TRUE, c(.25, .35, .40))         # tres grupos
d$edad <- round(rnorm(n, 35, 9))
z <- rnorm(n)
d$y1 <- r2(50 + 3 * (d$g2 == 2) + 2.5 * (d$g3 == 3) + 3 * (d$g2 == 2) * (d$g3 == 3) + .15 * (d$edad - 35) + 5 * z + rnorm(n, 0, 6))
d$y2 <- r2(20 + 1.5 * (d$g3 == 2) + 2 * z + rnorm(n, 0, 3))
d$y3 <- r2(exp(1 + .3 * z + .5 * rnorm(n)))            # asimétrica
b <- rnorm(n, 0, 4)                                    # medidas repetidas: 2 (tiempo) x 3 (tarea)
for (t in 1:2) for (k in 1:3)
  d[[paste0("t", t, "k", k)]] <- r2(30 + 2 * (t == 2) + (k - 1) * 1.2 + 2 * (t == 2) * (d$g2 == 2) + b + rnorm(n, 0, 2 + k * .6))
d$x1 <- r2(rnorm(n, 10, 2)); d$x2 <- r2(.5 * d$x1 + rnorm(n, 5, 2))
d$dv <- r2(5 + .8 * d$x1 - .3 * d$x2 + 1.2 * (d$g2 == 2) + .04 * d$edad + rnorm(n, 0, 2.5))
d$bin <- rbinom(n, 1, plogis(-4 + .35 * d$x1 + .7 * (d$g2 == 2)))
d$ord <- as.integer(cut(.4 * d$x1 + .8 * (d$g2 == 2) + rlogis(n), c(-Inf, 3, 4.6, 6, Inf)))
d$nom <- sapply(seq_len(n), function(i) sample(1:3, 1, prob = c(1, exp(-2.5 + .25 * d$x1[i]), exp(.4 - .8 * (d$g2[i] == 2)))))
d$likert1 <- pmin(5, pmax(1, round(3 + .8 * z + rnorm(n, 0, .8)))); d$likert2 <- pmin(5, pmax(1, round(3.2 + .7 * z + rnorm(n, 0, .8))))
u <- rnorm(n)                                          # tres dicotómicas relacionadas
d$dic1 <- as.integer(u + rnorm(n) > 0); d$dic2 <- as.integer(u + rnorm(n) > -.6); d$dic3 <- as.integer(u + rnorm(n) > .3)
P <- matrix(.35, 3, 3); diag(P) <- 1                   # nueve ítems, tres factores
f <- matrix(rnorm(3 * n), n) %*% chol(P)
for (j in 1:9) d[[paste0("i", j)]] <- pmin(5, pmax(1, round(3 + .85 * f[, (j - 1) %/% 3 + 1] * c(1, .9, .8)[(j - 1) %% 3 + 1] + rnorm(n, 0, .75))))
v <- sample(1:4, n, TRUE, c(.3, .3, .25, .15))         # tres jueces, cuatro categorías ordenadas
for (j in 1:3) d[[paste0("j", j)]] <- pmin(4, pmax(1, v + sample(-1:1, n, TRUE, c(.12, .74, .14))))
# Perdidos
if (otro) {
  for (v in c("y1", "y2", "t2k3", "dv", "i4", "likert1", "ord")) d[[v]][sample(n, sample(0:max(2, n %/% 25), 1))] <- NA
  utils::write.csv(d, arg[4], row.names = FALSE, na = "")
  quit("no")
}
d$y1[c(7, 60, 101)] <- NA; d$y2[c(12, 60)] <- NA; d$t2k3[c(5, 88)] <- NA; d$dv[c(33, 34)] <- NA
d$i4[c(20, 21)] <- NA; d$likert1[c(9, 90)] <- NA; d$ord[40] <- NA
utils::write.csv(d, "dev-docs/validacion/datos/validacion.csv", row.names = FALSE, na = "")
if (requireNamespace("haven", quietly = TRUE)) {
  s <- d
  lab <- function(x, l) haven::labelled(as.numeric(x), l)
  s$g2 <- lab(d$g2, c(Control = 1, Tratamiento = 2)); s$g3 <- lab(d$g3, c(A = 1, B = 2, C = 3)); s$bin <- lab(d$bin, c(No = 0, Si = 1))
  haven::write_sav(s, "dev-docs/validacion/datos/validacion.sav")
}
