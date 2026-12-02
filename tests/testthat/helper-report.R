# El informe APA (con el informe se añaden al final las referencias).
report_item <- function(r) {
  it <- Filter(function(it) it$type == "report", r$items)
  if (length(it)) it[[length(it)]] else utils::tail(r$items, 1)[[1]]
}
