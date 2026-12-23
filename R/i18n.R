# Traducciones ---------------------------------------------------------------
#
# Los textos de la interfaz están en inst/i18n/<idioma>.yaml, organizados por
# claves anidadas ("menu.data", "options.title"...). El idioma nunca es global:
# se pasa de forma explícita, porque cada sesión de Shiny puede tener el suyo.

#' Idiomas disponibles
#' @export
comet_languages <- function() c("es", "en")

.comet_env <- new.env(parent = emptyenv())

translations <- function() {
  if (is.null(.comet_env$translations)) {
    dir <- system.file("i18n", package = "comet")
    .comet_env$translations <- stats::setNames(
      lapply(comet_languages(), function(l) {
        # Se lee como UTF-8 sin convertir a la codificación del sistema, para
        # que funcione también en sesiones de R sin configuración UTF-8.
        lines <- readLines(file.path(dir, paste0(l, ".yaml")), encoding = "UTF-8", warn = FALSE)
        yaml::yaml.load(paste(lines, collapse = "\n"))
      }),
      comet_languages()
    )
  }
  .comet_env$translations
}

lookup_key <- function(dict, key) {
  out <- dict
  for (part in strsplit(key, ".", fixed = TRUE)[[1]]) {
    if (!is.list(out) || is.null(out[[part]])) return(NULL)
    out <- out[[part]]
  }
  out
}

#' Traduce una clave de la interfaz
#'
#' @param key Clave con puntos, p. ej. "menu.data".
#' @param lang Código de idioma ("es" o "en").
#' @param ... Valores para sustituir marcadores `\{nombre\}` en el texto. Los
#'   marcadores no deben llamarse como el principio de `key` o `lang` (p. ej.,
#'   `k` o `l`), porque R los confundiría con esos argumentos.
#' @return Texto traducido. Si la clave no existe en el idioma pedido se usa
#'   el español y, si tampoco existe, la propia clave.
#' @export
tr <- function(key, lang = "es", ...) {
  dict <- translations()
  value <- lookup_key(dict[[lang]], key)
  if (is.null(value)) value <- lookup_key(dict[["es"]], key)
  if (is.null(value)) value <- key
  vars <- list(...)
  for (name in names(vars)) {
    value <- gsub(paste0("{", name, "}"), vars[[name]], value, fixed = TRUE)
  }
  value
}

#' Devuelve un texto en el idioma pedido
#'
#' Las extensiones pueden dar sus textos de dos formas: como lista o vector con
#' nombres por idioma (`list(es = "Media", en = "Mean")`) o como una clave de
#' traducción del programa. Esta función acepta ambas.
#' @param x Texto: lista por idioma, clave de traducción o texto libre.
#' @param lang Idioma.
#' @export
localize <- function(x, lang = "es") {
  if (is.null(x)) return(NULL)
  if (!is.null(names(x)) && all(names(x) %in% comet_languages())) {
    value <- x[[lang]]
    if (is.null(value)) value <- x[[1]]
    return(as.character(value))
  }
  x <- as.character(x)
  if (length(x) == 1 && grepl("^[a-z_]+(\\.[a-z_0-9]+)+$", x)) return(tr(x, lang))
  x
}
