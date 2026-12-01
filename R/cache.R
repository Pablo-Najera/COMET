# Caché de cálculos costosos ------------------------------------------------------------------
#
# Guarda en memoria los resultados intermedios caros (análisis paralelo,
# bootEGA, ajustes de lavaan, correlaciones policóricas...) con una huella de
# todo aquello de lo que dependen (datos, opciones, semilla). Si al cambiar una
# opción la huella no cambia, se reutiliza el resultado. Se guardan como mucho
# los 40 más recientes.

.comet_cache <- new.env(parent = emptyenv())
.comet_cache$items <- list()
.comet_cache$max <- 40L

cached <- function(tag, key, expr) {
  if (isFALSE(getOption("comet.cache", TRUE))) return(expr)
  k <- paste0(tag, ":", rlang::hash(key))
  items <- .comet_cache$items
  if (!is.null(items[[k]])) {
    val <- items[[k]]
    .comet_cache$items <- c(items[names(items) != k], stats::setNames(list(val), k))
    return(val)
  }
  val <- force(expr)
  items[[k]] <- val
  if (length(items) > .comet_cache$max) items <- items[seq.int(length(items) - .comet_cache$max + 1, length(items))]
  .comet_cache$items <- items
  val
}

clear_cache <- function() .comet_cache$items <- list()
