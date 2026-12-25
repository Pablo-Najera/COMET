
test_that("creador, coautores y contribuidores salen de sus papeles en DESCRIPTION", {
  L <- function(k, ...) tr(k, "es", ...)
  p <- comet:::comet_people()
  expect_equal(p, list(creator = "Pablo N\u00e1jera", coauthors = character(0), contributors = character(0)))
  x <- comet:::comet_credits(L)
  expect_equal(x$creator, list(label = "Creador y mantenedor:", names = "Pablo N\u00e1jera"))
  expect_equal(x$coauthors$names, "\u2014"); expect_equal(x$contributors$names, "\u2014")
  q <- comet:::comet_people(c(person("A", "B", role = c("aut", "cre")), person("C", "D", role = "aut"), person("E", "F", role = "ctb")))
  expect_equal(q, list(creator = "A B", coauthors = "C D", contributors = "E F"))
  h <- as.character(comet:::about_modal(L, "es"))
  for (w in c("Coautores:", "Contribuidores:", "MECC")) expect_match(h, w, fixed = TRUE)
})

test_that("la ventana de QUALIA tiene su propio icono", {
  h <- paste(as.character(htmltools::findDependencies(comet:::quali_ui("es"))), as.character(htmltools::renderTags(comet:::quali_ui("es"))$head), collapse = " ")
  expect_match(h, "comet-www/quali-favicon.svg", fixed = TRUE); expect_no_match(h, "comet-www/favicon", fixed = TRUE)
  for (f in c("quali-favicon.svg", "quali-favicon-32.png", "quali-favicon-192.png", "quali-favicon.png", "quali-logo.svg"))
    expect_true(nzchar(system.file("app", "www", f, package = "comet")), info = f)
})
