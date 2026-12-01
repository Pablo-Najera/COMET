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
  # user_na = TRUE conserva los códigos de perdidos definidos en SPSS para
  # poder declararlos como tales.
  data <- haven::read_sav(path, user_na = TRUE)
  info <- lapply(data, function(x) {
    labs <- attr(x, "labels", exact = TRUE)
    lab <- attr(x, "label", exact = TRUE)
    raw <- unclass(haven::zap_formats(x))
    attributes(raw) <- NULL
    miss <- attr(x, "na_values", exact = TRUE)
    rng <- attr(x, "na_range", exact = TRUE)
    if (!is.null(rng) && is.numeric(raw)) {
      inside <- unique(raw[!is.na(raw) & raw >= rng[1] & raw <= rng[2]])
      miss <- c(miss, inside)
    }
    list(raw = raw, label = if (is.null(lab)) "" else as.character(lab),
         values = if (length(labs)) data.frame(value = as.character(unname(labs)), label = names(labs),
                                               stringsAsFactors = FALSE),
         missing = if (length(miss)) as.character(miss) else character(0))
  })
  raw <- as.data.frame(lapply(info, `[[`, "raw"), stringsAsFactors = FALSE, optional = TRUE)
  names(raw) <- names(data)
  ds <- comet_dataset(raw, name)
  for (v in names(info)) {
    i <- info[[v]]
    ds <- set_variable_info(ds, v, label = i$label, values = i$values, missing = i$missing)
    # Variables con etiquetas de valor: se tratan como nominales.
    if (!is.null(i$values) && nrow(i$values)) ds <- set_measure(ds, v, "nominal")
  }
  ds
}

#' Conjunto de datos de ejemplo
#'
#' Datos simulados de un estudio ficticio sobre ansiedad, con un grupo de
#' tratamiento y uno de control, y una escala de seis ítems.
#' @export
# Datos de ejemplo: un estudio de intervención con dos cuestionarios, la
# Escala de ansiedad (ans1-ans6; unidimensional) y el Cuestionario de
# afrontamiento (apoyo social, apo1-apo4; resolución de problemas, pro1-pro4;
# evitación, evi1-evi4), generado con dev-docs/datos/generar_afrontamiento.R.
example_dataset <- function() {
  ds <- read_data(system.file("extdata", "ejemplo.csv", package = "comet"), name = "ejemplo")
  labels <- c(
    id = "Identificador del participante",
    grupo = "Condici\u00f3n experimental",
    sexo = "Sexo",
    edad = "Edad (a\u00f1os)",
    ansiedad_pre = "Ansiedad antes de la intervenci\u00f3n",
    ansiedad_post = "Ansiedad despu\u00e9s de la intervenci\u00f3n",
    ansiedad_seguimiento = "Ansiedad en el seguimiento",
    satisfaccion = "Satisfacci\u00f3n con la intervenci\u00f3n",
    ans1 = "Escala de ansiedad: Me preocupo por cosas sin importancia",
    ans2 = "Escala de ansiedad: Me cuesta relajarme",
    ans3 = "Escala de ansiedad: Me siento nervioso/a",
    ans4 = "Escala de ansiedad: Me cuesta dormir por las preocupaciones",
    ans5 = "Escala de ansiedad: Me siento tenso/a",
    ans6 = "Escala de ansiedad: Me inquieto con facilidad",
    apo1 = "Afrontamiento, apoyo social: Pido consejo a alguien de confianza",
    apo2 = "Afrontamiento, apoyo social: Hablo con alguien sobre c\u00f3mo me siento",
    apo3 = "Afrontamiento, apoyo social: Busco el apoyo de amigos o familiares",
    apo4 = "Afrontamiento, apoyo social: Pido ayuda a otras personas para resolverlo",
    pro1 = "Afrontamiento, resoluci\u00f3n de problemas: Hago un plan para resolver el problema",
    pro2 = "Afrontamiento, resoluci\u00f3n de problemas: Me concentro en lo que puedo hacer",
    pro3 = "Afrontamiento, resoluci\u00f3n de problemas: Busco informaci\u00f3n sobre el problema",
    pro4 = "Afrontamiento, resoluci\u00f3n de problemas: Analizo el problema paso a paso",
    evi1 = "Afrontamiento, evitaci\u00f3n: Intento no pensar en el problema",
    evi2 = "Afrontamiento, evitaci\u00f3n: Hago como si no hubiera pasado nada",
    evi3 = "Afrontamiento, evitaci\u00f3n: Me distraigo con otras cosas para no pensar en ello",
    evi4 = "Afrontamiento, evitaci\u00f3n: Evito las situaciones que me lo recuerdan"
  )
  for (v in names(labels)) ds <- set_variable_info(ds, v, label = labels[[v]])
  ds <- set_variable_info(ds, "sexo", values = data.frame(value = c("1", "2"), label = c("Mujer", "Hombre")))
  ds <- set_measure(ds, "sexo", "nominal")
  ds <- set_variable_info(ds, "satisfaccion",
                          values = data.frame(value = c("Baja", "Media", "Alta"), label = c("Baja", "Media", "Alta")))
  ds <- set_measure(ds, "satisfaccion", "ordinal")
  ds <- set_variable_info(ds, "ans4", missing = "9")
  ds
}
