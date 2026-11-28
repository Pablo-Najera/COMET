# Importación de datos ------------------------------------------------------

#' Formatos de archivo admitidos
#' @export
supported_extensions <- function() c("csv", "tsv", "txt", "xlsx", "xls", "sav")

#' Lee un archivo de datos y lo convierte en un conjunto de datos de COMET
#'
#' Admite CSV/TSV/TXT (con detección automática del separador y de la coma
#' decimal), Excel (.xlsx, .xls) y SPSS (.sav). De los archivos de SPSS se
#' conservan las etiquetas de variables y de valores.
#'
#' @param path Ruta del archivo.
#' @param name Nombre del conjunto de datos; por defecto, el nombre del
#'   archivo sin extensión.
#' @param ext Extensión, si no puede deducirse de `path` (en Shiny, el
#'   archivo subido se guarda con un nombre temporal).
#' @export
read_data <- function(path, name = NULL, ext = NULL) {
  if (is.null(ext)) ext <- tools::file_ext(path)
  ext <- tolower(ext)
  if (is.null(name)) name <- tools::file_path_sans_ext(basename(path))
  if (!ext %in% supported_extensions()) {
    stop(errorCondition(paste("Formato no admitido:", ext), class = "comet_bad_format"))
  }
  switch(ext,
    csv = , tsv = , txt = read_delimited(path, name),
    xlsx = , xls = read_excel_file(path, name),
    sav = read_spss_file(path, name)
  )
}

read_delimited <- function(path, name) {
  first <- readLines(path, n = 5, warn = FALSE, encoding = "UTF-8")
  encoding <- if (all(validUTF8(first))) "UTF-8" else "latin1"
  first <- readLines(path, n = 5, warn = FALSE, encoding = encoding)
  first <- first[nzchar(first)]
  count <- function(ch) sum(lengths(regmatches(first, gregexpr(ch, first, fixed = TRUE))))
  counts <- c(";" = count(";"), "\t" = count("\t"), "," = count(","))
  sep <- names(counts)[which.max(counts)]
  if (all(counts == 0)) sep <- ","
  # Con punto y coma como separador (habitual en Excel en español), la coma
  # suele ser el separador decimal.
  dec <- if (sep == ";") "," else "."

  data <- utils::read.table(
    path, header = TRUE, sep = sep, dec = dec, quote = "\"",
    na.strings = c("", "NA"), check.names = FALSE, strip.white = TRUE,
    stringsAsFactors = FALSE, fileEncoding = encoding, comment.char = ""
  )
  comet_dataset(data, name)
}

read_excel_file <- function(path, name) {
  data <- readxl::read_excel(path, sheet = 1, .name_repair = "unique_quiet")
  comet_dataset(as.data.frame(data), name)
}

read_spss_file <- function(path, name) {
  data <- haven::read_sav(path, user_na = FALSE)
  labels <- vapply(data, function(x) {
    lab <- attr(x, "label", exact = TRUE)
    if (is.null(lab)) "" else as.character(lab)
  }, character(1))
  measures <- c()
  for (v in names(data)) {
    x <- data[[v]]
    if (inherits(x, "haven_labelled")) {
      # Variables con etiquetas de valor: se tratan como categóricas,
      # usando las etiquetas como niveles.
      data[[v]] <- haven::as_factor(x, levels = "default")
      measures[v] <- "nominal"
    } else {
      data[[v]] <- haven::zap_labels(haven::zap_formats(x))
    }
  }
  comet_dataset(as.data.frame(data), name, measures = measures, labels = labels)
}

#' Conjunto de datos de ejemplo
#'
#' Datos simulados de un estudio ficticio sobre ansiedad, con un grupo de
#' tratamiento y uno de control, y una escala de seis ítems.
#' @export
example_dataset <- function() {
  read_data(system.file("extdata", "ejemplo.csv", package = "comet"), name = "ejemplo")
}
