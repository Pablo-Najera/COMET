# Análisis cualitativo: modelo, importación, análisis, base de datos y ventana.

do_op <- function(q, ...) quali_apply(q, list(...))
bad <- function(expr, key) {
  e <- tryCatch({ expr; NULL }, comet_quali = function(e) e$key)
  expect_equal(e, paste0("quali.err_", key))
}
small <- function() {
  q <- quali_project()
  q <- do_op(q, type = "doc_add", name = "A", text = "uno dos tres cuatro\ncinco seis", participant = "p1")$q   # d1
  q <- do_op(q, type = "doc_add", name = "B", text = "siete ocho nueve", participant = "p2")$q                   # d2
  q <- do_op(q, type = "code_add", name = "X")$q                                                                 # c3
  q <- do_op(q, type = "code_add", name = "Y", parent = "c3")$q                                                  # c4
  do_op(q, type = "code_add", name = "Z", levels = list("Baja", "Alta"))$q                                       # c5
}

test_that("los segmentos, c\u00f3digos y niveles se crean, cambian y borran", {
  q <- small()
  r <- do_op(q, type = "segment_code", doc = "d1", start = 0, end = 7, code = "c4")
  q <- r$q
  expect_equal(q$docs$d1$status, "coding")
  expect_equal(nrow(q$segments), 1)
  # El mismo tramo con otro código es el mismo segmento.
  q <- do_op(q, type = "segment_code", doc = "d1", start = 0, end = 7, code = "c5", value = 2)$q
  expect_equal(nrow(q$segments), 1); expect_equal(nrow(q$codings), 2)
  expect_equal(q$codings$value, c(NA, 2L))
  # Un nivel que no existe queda sin indicar.
  expect_true(is.na(do_op(q, type = "segment_add_code", id = r$id, code = "c5", value = 9)$q$codings$value[2]))
  # Al reducir la escala, se conserva el nivel por su nombre.
  expect_equal(do_op(q, type = "code_update", id = "c5", levels = list("Alta"))$q$codings$value[2], 1L)
  expect_equal(do_op(q, type = "code_update", id = "c5", levels = list("Poca", "Mucha"))$q$codings$value[2], 2L)
  # Sin códigos ni memo, el segmento desaparece.
  q2 <- do_op(q, type = "segment_remove_code", id = r$id, code = "c4")$q
  expect_equal(nrow(q2$segments), 1)
  expect_equal(nrow(do_op(q2, type = "segment_remove_code", id = r$id, code = "c5")$q$segments), 0)
  bad(do_op(q, type = "segment_code", doc = "d1", start = 5, end = 500, code = "c4"), "segment")
  expect_equal(do_op(q, type = "doc_update", id = "d2", text = "otro")$q$docs$d2$text, "otro")
})

test_that("el \u00e1rbol de c\u00f3digos se mueve, fusiona y borra sin perder segmentos", {
  q <- small()
  q <- do_op(q, type = "segment_code", doc = "d1", start = 0, end = 3, code = "c3")$q
  q <- do_op(q, type = "segment_code", doc = "d1", start = 0, end = 3, code = "c4")$q
  q <- do_op(q, type = "segment_code", doc = "d2", start = 0, end = 5, code = "c4")$q
  bad(do_op(q, type = "code_move", id = "c3", parent = "c4"), "move")
  bad(do_op(q, type = "code_merge", id = "c3", to = "c4"), "merge")
  bad(do_op(q, type = "code_add", name = "x"), "code_exists")
  m <- do_op(q, type = "code_merge", id = "c4", to = "c3")$q
  expect_equal(nrow(m$codings), 2)            # el segmento con los dos, una vez
  expect_setequal(names(m$codes), c("c3", "c5"))
  mv <- do_op(q, type = "code_move", id = "c5", parent = "", before = "c3")$q
  expect_equal(quali_tree(mv)$id, c("c5", "c3", "c4"))
  d <- do_op(q, type = "code_delete", id = "c3")$q
  expect_equal(nrow(d$segments), 0); expect_equal(names(d$codes), "c5")
})

test_that("las relaciones no se repiten y se borran con sus segmentos", {
  q <- small()
  a <- do_op(q, type = "segment_code", doc = "d1", start = 0, end = 3, code = "c3"); q <- a$q
  b <- do_op(q, type = "segment_code", doc = "d2", start = 0, end = 5, code = "c5"); q <- b$q
  q <- do_op(q, type = "link_add", from = a$id, to = b$id, link_type = "r1")$q
  bad(do_op(q, type = "link_add", from = a$id, to = b$id, link_type = "r1"), "link_exists")
  # La direccional se puede poner también al revés; la bidireccional, no.
  expect_equal(nrow(do_op(q, type = "link_add", from = b$id, to = a$id, link_type = "r1")$q$links), 2)
  q <- do_op(q, type = "link_add", from = a$id, to = b$id, link_type = "r2")$q
  bad(do_op(q, type = "link_add", from = b$id, to = a$id, link_type = "r2"), "link_exists")
  expect_equal(nrow(do_op(q, type = "segment_delete", id = b$id)$q$links), 0)
  expect_equal(nrow(do_op(q, type = "doc_delete", id = "d2")$q$links), 0)
  expect_equal(nrow(do_op(q, type = "link_type_delete", id = "r2")$q$links), 1)
})

test_that("recuentos, porcentaje del texto y coocurrencias coinciden con el c\u00e1lculo directo", {
  expect_equal(quali_covered(c(0, 5, 20), c(10, 12, 25)), 17)
  expect_equal(quali_covered(c(0, 2), c(10, 5)), 10)
  set.seed(4)
  q <- quali_project()
  q <- do_op(q, type = "doc_add", name = "A", text = strrep("abcdefghi ", 40))$q
  q <- do_op(q, type = "doc_add", name = "B", text = strrep("abcdefghi ", 30))$q
  for (k in c("K1", "K2", "K3")) q <- do_op(q, type = "code_add", name = k)$q
  codes <- names(q$codes)
  for (i in 1:50) {
    s <- sample(0:250, 1)
    q <- do_op(q, type = "segment_code", doc = sample(c("d1", "d2"), 1), start = s, end = s + sample(5:40, 1), code = sample(codes, 1))$q
    if (i %% 5 == 0) q <- do_op(q, type = "segment_add_code", id = utils::tail(q$segments$id, 1), code = sample(codes, 1))$q
  }
  s <- quali_scope(q, quali_analysis_defaults())
  segs <- quali_code_segments(s$q, s$codes)
  # Texto cubierto: marcando los caracteres uno a uno.
  sg <- q$segments
  for (k in codes) {
    z <- sg[sg$id %in% segs[[k]], ]
    brute <- sum(vapply(c("d1", "d2"), function(d) length(unique(unlist(Map(function(a, b) seq(a, b - 1), z$start[z$doc == d], z$end[z$doc == d])))), 0L))
    expect_equal(sum(vapply(split(z, z$doc), function(y) quali_covered(y$start, y$end), 0)), brute)
  }
  # Coocurrencias: pares de segmentos {x, y} que se solapan, uno con cada código.
  m <- quali_cooc_matrix(s, segs)
  for (i in 2:3) for (j in 1:(i - 1)) {
    pairs <- expand.grid(x = segs[[i]], y = segs[[j]], stringsAsFactors = FALSE)
    a <- sg[match(pairs$x, sg$id), ]; b <- sg[match(pairs$y, sg$id), ]
    ok <- a$doc == b$doc & a$start < b$end & b$start < a$end
    key <- unique(paste(pmin(pairs$x, pairs$y), pmax(pairs$x, pairs$y))[ok])
    expect_equal(m[i, j], length(key))
  }
})

test_that("los an\u00e1lisis del ejemplo dan los valores esperados, en los dos idiomas", {
  q <- quali_example()
  expect_equal(quali_validate(q)[names(q)], q)
  expect_true(project_plain_data(q))
  all <- list(freq = TRUE, matrix = TRUE, segments = TRUE, cross = TRUE, cross_cols = "attr:Curso", map = TRUE, cooc = TRUE, relations = TRUE, line = TRUE, codebook = TRUE, words = TRUE, cloud = TRUE,
              kwic = TRUE, term = "exam*", exclude_speakers = "E")
  for (l in c("es", "en")) {
    r <- quali_run(q, all, l)
    expect_false(any(vapply(r$items, `[[`, "", "type") %in% c("error", "note")))
    # Ningún texto sin traducir.
    expect_false(grepl("quali\\.", as.character(quali_render(r, utils::modifyList(default_settings(), list(lang = l))))))
  }
  # Por defecto, ningún análisis marcado (Pablo, 30-12).
  z <- quali_run(q)
  expect_length(z$items, 1); expect_match(z$items[[1]]$text, "Marca alg\u00fan an\u00e1lisis")
  r <- quali_run(q, all)
  t1 <- r$items[[1]]$data
  expect_equal(t1$n, c(6, 3, 4, 5, 1, 2, 2, 6, 3, 2, 1, 6))
  expect_equal(t1$units[[2]], c(2, 200 / 3))
  # Con los recuentos directos, una categoría sin segmentos propios tiene 0.
  expect_equal(quali_run(q, list(freq = TRUE, subcodes = FALSE))$items[[1]]$data$n[1], 0)
  # Donde coinciden dos códigos.
  phy <- names(q$codes)[vapply(q$codes, `[[`, "", "name") == "F\u00edsicas"]
  cog <- names(q$codes)[vapply(q$codes, `[[`, "", "name") == "Cognitivas"]
  z <- quali_run(q, list(codes = c(phy, cog), match = "all", segments = TRUE))
  expect_equal(nrow(z$items[[1]]$groups[[1]]$rows), 1)
  # Exportación a Word de todos los elementos.
  f <- tempfile(fileext = ".docx")
  export_results_docx(list(list(id = "q", title = "Cualitativo", result = quali_plain_items(r))), f)
  expect_gt(file.size(f), 5000)
})

test_that("palabras y palabras en contexto", {
  d <- quali_word_counts(c("Marta: El examen, el Examen y la ansiedad.", "Examen final"), "es")
  expect_equal(d$n[d$word == "examen"], 3); expect_false("marta" %in% d$word); expect_false("el" %in% d$word)
  q <- do_op(quali_project(), type = "doc_add", name = "A", text = "La ansiedad sube.\nAnsiosa, muy ansiosa (c+d).")$q
  k <- quali_kwic_data(q, "d1", "ansi*")
  expect_equal(k$key, c("ansiedad", "Ansiosa", "ansiosa"))
  expect_equal(substring(q$docs$d1$text, k$start + 1, k$end), k$key)
  expect_null(quali_kwic_data(q, "d1", "ansi"))
  expect_equal(quali_paragraph("a\n\nb\nc", c(0, 3, 5)), c(1, 2, 3))
})

test_that("la base tiene una fila por unidad, con los documentos elegidos y los niveles", {
  q <- quali_example()
  ds <- quali_dataset(q, "participant", c("presence", "n"))
  # Solo los documentos codificados.
  expect_equal(ds$data$participante, c("P001", "P002", "P003"))
  expect_equal(ds$data$intensidad_baja_n, c(0, 1, 0)); expect_equal(ds$data$intensidad_media_n, c(1, 0, 0))
  expect_equal(ds$data$intensidad_alta_n, c(1, 0, 3)); expect_equal(ds$data$intensidad_alta_p, c(1, 0, 1))
  expect_false(any(grepl("nivel", names(ds$data))))
  expect_equal(ds$vars$intensidad_p$measure, "nominal")
  expect_equal(ds$data$edad, c(18, 21, 22))
  # Dos documentos de una persona: se suman los elegidos.
  q2 <- quali_apply(q, list(type = "doc_update", id = "d4", participant = "P001"))$q
  d2 <- quali_dataset(q2, "participant", "n")
  expect_equal(d2$data$n_documentos[1], 1)
  d3 <- quali_dataset(q2, "participant", "n", docs = names(q2$docs))
  expect_equal(d3$data$n_documentos[1], 2); expect_equal(d3$data$intensidad_n[1], 2)
  expect_gt(d3$data$n_palabras[1], d2$data$n_palabras[1])
  # Unión con otra base y actualización sin duplicar.
  m <- quali_merge(example_dataset(), ds, "id")
  expect_equal(m$matched, 3); expect_equal(nrow(m$ds$data), 120)
  expect_true(is.na(m$ds$data$intensidad_n[4]))   # quien no está, perdido (no 0)
  expect_equal(m$ds$data$edad, example_dataset()$data$edad)
  expect_true("edad_2" %in% names(m$ds$data))
  expect_equal(names(quali_merge(m$ds, ds, "id")$ds$data), names(m$ds$data))
  bad(quali_merge(example_dataset(), ds, "grupo"), "key_dup")
  # Los análisis de COMET funcionan con ella.
  expect_false("error" %in% vapply(run_analysis("descriptives", ds, list(vars = "n_palabras"))$items, `[[`, "", "type"))
})

test_that("se lee el texto de Word, OpenDocument y texto con distintas codificaciones", {
  dir <- tempfile(); dir.create(dir); old <- setwd(dir); on.exit(setwd(old))
  zip_with <- function(file, part, xml) {
    dir.create(dirname(part), showWarnings = FALSE)
    writeLines(enc2utf8(xml), part, useBytes = TRUE); zip::zip(file, part, include_directories = FALSE, mode = "mirror")
  }
  w <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  zip_with("a.docx", "word/document.xml", paste0("<?xml version=\"1.0\" encoding=\"UTF-8\"?><w:document ", w, "><w:body>",
    "<w:p><w:r><w:t>Ma\u00f1ana</w:t></w:r><w:r><w:t xml:space=\"preserve\"> </w:t></w:r><w:r><w:t>voy</w:t></w:r><w:del><w:r><w:delText>NO</w:delText></w:r></w:del></w:p>",
    "<w:p><w:r><w:t>uno</w:t><w:br/><w:t>dos</w:t></w:r></w:p></w:body></w:document>"))
  expect_equal(quali_read_document("a.docx"), "Ma\u00f1ana voy\nuno\ndos")
  zip_with("a.odt", "content.xml", paste0("<office:document-content xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" ",
    "xmlns:text=\"urn:oasis:names:tc:opendocument:xmlns:text:1.0\"><office:body><office:text><text:p>Hola <text:span>a</text:span><text:s/>todos</text:p>",
    "<text:h>Fin</text:h></office:text></office:body></office:document-content>"))
  expect_equal(quali_read_document("a.odt"), "Hola a todos\nFin")
  writeBin(as.raw(c(0x61, 0xf1, 0x6f, 0x0d, 0x0a, 0x62)), "l.txt")
  expect_equal(quali_read_document("l.txt"), "a\u00f1o\nb")
  expect_equal(quali_clean_text("cancio\u0301n\u00a0y\tn\u0303"), "canci\u00f3n y \u00f1")
  bad(quali_read_document("x.doc"), "doc_old"); bad(quali_read_document("x.png"), "format")
  file.create("v.txt"); bad(quali_read_document("v.txt"), "empty_doc")
  writeLines("no es un zip", "z.docx"); bad(quali_read_document("z.docx"), "read")
})

test_that("el texto de un PDF se une por p\u00e1rrafos, sin cabeceras ni n\u00fameros de p\u00e1gina", {
  l <- "esta l\u00ednea es larga y llega hasta el margen derecho de la hoja"
  pages <- c(paste("Proyecto X", "", "E: \u00bfC\u00f3mo fue?", paste("Ana:", l), l, "y termin\u00f3 as\u00ed.", "Otro p\u00e1rrafo que empie-", "za cortado", "1", sep = "\n"),
             paste("Proyecto X", "", l, "fin.", "2", sep = "\n"), paste("Proyecto X", "", "E: Gracias.", "3", sep = "\n"))
  out <- quali_reflow(pages)
  expect_equal(out[1:2], c("E: \u00bfC\u00f3mo fue?", paste("Ana:", l, l, "y termin\u00f3 as\u00ed.")))
  expect_true(any(grepl("empieza cortado", out))); expect_equal(utils::tail(out, 1), "E: Gracias.")
  expect_false(any(grepl("Proyecto X|^[0-9]+$", out)))
})

test_that("el proyecto .comet guarda lo cualitativo y un archivo da\u00f1ado no falla", {
  f <- tempfile(fileext = ".comet"); q <- quali_example()
  save_project(f, example_dataset(), quali = q)
  expect_equal(read_project(f)$quali[names(q)], q)
  save_project(f, example_dataset()); expect_null(read_project(f)$quali)
  b <- q
  b$segments$end[1] <- 1e6L; b$codes[[2]]$parent <- "nada"; b$codes[[1]]$color <- "red;background:url(x)"; b$codings$code[3] <- "zz"
  v <- quali_validate(b)
  expect_equal(nrow(v$segments), nrow(q$segments) - 1); expect_match(v$codes[[1]]$color, "^#[0-9a-f]{6}$")
  expect_true(all(v$codings$segment %in% v$segments$id) && all(v$links$from %in% v$segments$id))
  b$codes[[2]]$parent <- names(b$codes)[2]
  expect_setequal(quali_tree(quali_validate(b))$id, names(q$codes))
  expect_null(quali_validate(list(a = 1)))
})

test_that("la ventana cualitativa y la principal comparten el proyecto", {
  hub <- quali_hub()
  on.exit(quali_hub_close(hub))
  shiny::testServer(function(input, output, session) quali_server(input, output, session, hub), {
    session$setInputs(cq_example = list(nonce = 1))
    expect_length(hub$q()$docs, 4)
    n <- nrow(hub$q()$segments)
    session$setInputs(cq_op = list(ops = list(list(type = "segment_code", doc = "d3", start = 0, end = 5, new_code = "Nuevo")), call = 1))
    expect_equal(nrow(hub$q()$segments), n + 1)
    session$setInputs(cq_history = list(dir = "undo", nonce = 1)); expect_equal(nrow(hub$q()$segments), n)
    session$setInputs(cq_history = list(dir = "redo", nonce = 2)); expect_equal(nrow(hub$q()$segments), n + 1)
    # Un cambio imposible no deja nada a medias.
    before <- hub$q()
    session$setInputs(cq_op = list(ops = list(list(type = "code_add", name = "Otro"), list(type = "code_add", name = "Otro")), call = 2))
    expect_identical(hub$q(), before)
    session$setInputs(cq_analysis = list(freq = TRUE, codes = NULL))
    expect_match(as.character(output$cq_results$html), "Frecuencia de los c\u00f3digos")
    session$setInputs(cq_export = list(to = "new", nonce = 1))
    expect_s3_class(hub$incoming()$ds, "comet_dataset")
  })
  shiny::testServer(app_server, {
    quali_hub_set(hub, quali_example())
    session$flushReact()
    f <- tempfile(fileext = ".comet")
    save_project(f, NULL, quali = shiny::isolate(hub$q()))
    session$setInputs(ribbon_action = list(action = "example", nonce = 1))
    hub$incoming(list(ds = quali_merge(dataset(), quali_dataset(hub$q(), "participant"), "id")$ds, merge = TRUE, nonce = 1))
    session$flushReact()
    expect_true("intensidad_alta_n" %in% names(dataset()$data))
    session$setInputs(confirm_new_project = 1)
    expect_null(hub$q())
    session$setInputs(project_file = data.frame(name = "x.comet", datapath = f))
    expect_length(hub$q()$docs, 4)
  })
})

test_that("la copia de seguridad se ofrece solo si qued\u00f3 trabajo sin guardar", {
  home <- tempfile(); old <- Sys.getenv("LOCALAPPDATA", NA)
  Sys.setenv(LOCALAPPDATA = home); op <- options(comet.recovery = TRUE)
  on.exit({ options(op); if (is.na(old)) Sys.unsetenv("LOCALAPPDATA") else Sys.setenv(LOCALAPPDATA = old) })
  expect_null(quali_recovery_find())
  quali_recovery_write("abc", quali_example())
  x <- quali_recovery_find()
  expect_length(x$q$docs, 4)
  # La de una ventana abierta no se ofrece.
  hub <- quali_hub(); quali_recovery_clear("abc"); quali_recovery_write(hub$token, quali_example())
  expect_null(quali_recovery_find()); quali_hub_close(hub); expect_false(is.null(quali_recovery_find()))
  quali_recovery_clear(hub$token); expect_null(quali_recovery_find())
  options(comet.recovery = NULL); quali_recovery_write("abc", quali_example()); expect_length(list.files(quali_recovery_dir()), 0)
})

# cuali.02 ----------------------------------------------------------------------------------------

id_of <- function(q, name) names(q$codes)[vapply(q$codes, `[[`, "", "name") == name]

test_that("los documentos se eligen por estado, atributos y a mano", {
  q <- quali_example(); docs <- names(q$docs)
  pick <- function(...) quali_select_docs(q, quali_analysis_options(list(...)))
  expect_equal(pick(), docs[1:3])
  expect_equal(pick(doc_status = c("coded", "checked")), docs)
  expect_equal(pick(doc_status = list()), character(0))
  expect_equal(pick(doc_filters = list(list(attr = "Curso", values = "Tercero"))), docs[2:3])
  expect_equal(pick(doc_filters = list(list(attr = "Edad", min = 21, max = NULL))), docs[2:3])
  expect_equal(pick(doc_filters = list(list(attr = "Edad", min = 18, max = 21), list(attr = "Curso", values = list("Primero", "Tercero")))), docs[1:2])
  # Un filtro sin elegir nada no filtra; uno de un atributo que ya no existe, tampoco.
  expect_equal(pick(doc_filters = list(list(attr = "Curso", values = list()), list(attr = "Nada", values = "x"))), docs[1:3])
  expect_equal(pick(doc_add = docs[4], doc_remove = docs[1]), docs[2:4])
  # Sin valor en el atributo: fuera de un rango, y elegible como «sin valor».
  q$docs[[2]]$attrs <- list()
  expect_equal(pick(doc_filters = list(list(attr = "Edad", min = 1, max = 99))), docs[c(1, 3)])
  expect_equal(pick(doc_filters = list(list(attr = "Curso", values = ""))), docs[2])
  # Se avisa si entra alguno sin terminar.
  r <- quali_run(q, list(freq = TRUE, doc_add = docs[4]))
  expect_match(r$items[[1]]$text, "sin terminar de codificar")
  expect_match(quali_run(q, list(doc_status = list()))$items[[1]]$text, "Ning\u00fan documento cumple")
  expect_error(quali_dataset(q, docs = character(0)), class = "comet_quali")
})

test_that("las tablas cruzadas coinciden con el recuento directo", {
  q <- quali_example()
  s <- quali_scope(q, quali_analysis_defaults()); sg <- s$q$segments
  int <- id_of(q, "Intensidad"); man <- id_of(q, "Manifestaciones")
  count <- function(r, k, by) quali_cross_counts(s, quali_cross_items(s, r, TRUE), quali_cross_items(s, k, TRUE), by)
  z <- count(paste0("cat:", man), paste0("lev:", int), "segment")
  # Físicas y Cognitivas (filas) por Baja, Media y Alta: segmentos que se tocan.
  brute <- outer(c("F\u00edsicas", "Cognitivas"), 1:3, Vectorize(function(a, v) {
    x <- sg[sg$id %in% q$codings$segment[q$codings$code == id_of(q, a)], ]
    y <- sg[sg$id %in% q$codings$segment[q$codings$code == int & q$codings$value == v], ]
    sum(vapply(seq_len(nrow(x)), function(i) any(y$doc == x$doc[i] & y$start < x$end[i] & y$end > x$start[i]), TRUE))
  }))
  expect_equal(z$n, brute); expect_equal(z$row, c(3, 4)); expect_equal(z$n, rbind(c(0, 1, 2), c(1, 1, 1)))
  # Por documentos y por participantes, con dos documentos de la misma persona.
  expect_equal(count("attr:Curso", paste0("lev:", int), "document")$n, rbind(c(0, 1, 1), c(1, 0, 1)))
  q2 <- quali_apply(q, list(type = "doc_update", id = "d3", participant = "P002"))$q
  s <- quali_scope(q2, quali_analysis_defaults())
  p <- count(paste0("cat:", man), "attr:Curso", "participant")
  expect_equal(p$col, c(1, 1)); expect_equal(p$n, rbind(c(1, 1), c(1, 1)))
  # Frecuencias por participante: dos personas, no tres documentos.
  f <- quali_run(q2, list(freq = TRUE, matrix = TRUE, unit = "participant"))$items[[1]]$data
  expect_equal(f$units[[1]], c(2, 100)); expect_equal(f$units[[2]], c(2, 100)); expect_equal(f$units[[5]], c(1, 50))
  mt <- quali_run(q2, list(freq = TRUE, matrix = TRUE, unit = "participant"))$items[[3]]$data
  expect_equal(names(mt), c("row", "c1", "c2")); expect_equal(mt$c2[1], 3)
  # Un código consigo mismo o con su categoría no se cruza.
  expect_true(is.na(count("codes", "codes", "document")$n[1, 2]))
  # Porcentajes: de fila y de columna.
  pct <- function(...) quali_run(q, c(list(cross = TRUE, freq = FALSE, matrix = FALSE, segments = FALSE), list(...)))$items[[1]]$data
  a <- pct(cross_rows = paste0("cat:", man), cross_cols = "attr:Curso", cross_pct = "col")
  expect_equal(a$c2[[1]], c(1, 50)); expect_equal(a$c1[[1]], c(1, 100))
  b <- pct(cross_rows = paste0("cat:", man), cross_cols = paste0("lev:", int), cross_by = "segment", cross_pct = "col")
  expect_equal(b$c3[[1]], c(2, 200 / 3))      # se da el de fila
  # Los niveles ya no tienen media.
  lv <- quali_run(q, list(freq = TRUE))$items[[2]]
  expect_equal(lv$data$n, c(1, 1, 4)); expect_false("m" %in% names(lv$data)); expect_equal(lv$data$units[[3]], c(2, 200 / 3))
})

test_that("dividir reparte los segmentos y conserva niveles, relaciones y lo no repartido", {
  q <- quali_example(); int <- id_of(q, "Intensidad"); soc <- id_of(q, "Apoyo social")
  own <- q$codings$segment[q$codings$code == int]; n <- nrow(q$codings)
  r <- do_op(q, type = "code_split", id = int, parts = list(list(name = "Propia", segments = as.list(own[1:2])), list(name = "Ajena", segments = own[3]), list(name = "Vac\u00edo", segments = list())))$q
  expect_equal(nrow(r$codings), n)
  a <- id_of(r, "Propia"); expect_equal(r$codes[[a]]$parent, int); expect_equal(r$codes[[a]]$levels, q$codes[[int]]$levels)
  expect_equal(r$codings$segment[r$codings$code == a], own[1:2])
  expect_equal(sort(r$codings$value[r$codings$code == a]), sort(q$codings$value[q$codings$code == int][1:2]))
  expect_equal(sum(r$codings$code == int), length(own) - 3)
  # El recuento de la categoría no cambia.
  s <- quali_scope(r, quali_analysis_defaults()); expect_length(quali_code_segments(s$q, int)[[1]], length(own))
  # Las relaciones siguen al código nuevo.
  l <- q$links[q$links$from_code == soc, ][1, ]
  r2 <- do_op(q, type = "code_split", id = soc, parts = list(list(name = "Hermana", segments = l$from)))$q
  expect_equal(r2$links$from_code[r2$links$id == l$id], id_of(r2, "Hermana"))
  bad(do_op(q, type = "code_split", id = int, parts = list(list(name = " ", segments = own[1]))), "split")
  bad(do_op(q, type = "code_split", id = int, parts = list(list(name = "A", segments = own[1]), list(name = "B", segments = own[1]))), "segment")
})

test_that("el mapa guarda posiciones y relaciones, con su respaldo en los textos", {
  q <- quali_example(); f <- id_of(q, "Familia"); co <- id_of(q, "Cognitivas"); ph <- id_of(q, "F\u00edsicas"); mo <- id_of(q, "Dinero y becas")
  l <- q$code_links
  at <- function(a, b) which(l$from == a & l$to == b)
  expect_equal(quali_map_support(q, at(f, co))$same, TRUE)
  expect_equal(nrow(quali_map_support(q, at(mo, co))), 0)
  # Bidireccional: vale dibujada al revés, y no se repite en ninguno de los dos sentidos.
  expect_equal(quali_map_support(q, at(co, ph))$same, TRUE)
  bad(do_op(q, type = "code_link_add", from = ph, to = co, link_type = "r2"), "code_link_exists")
  bad(do_op(q, type = "code_link_add", from = ph, to = ph, link_type = "r2"), "link")
  # Una relación con un código fuera del mapa lo añade, sin mover los demás ni encimarlo.
  pl <- id_of(q, "Planificaci\u00f3n")
  a <- do_op(q, type = "code_link_add", from = pl, to = co, link_type = "r1")$q
  expect_equal(a$map[names(q$map)], q$map)
  d <- vapply(q$map, function(p) max(abs(p - a$map[[pl]]) / c(180, 60)), 0); expect_true(all(d >= 1))
  # Quitarlo del mapa quita sus relaciones; borrar el código, también.
  expect_false(any(c(do_op(q, type = "map_remove", ids = co)$q$code_links$to) == co))
  g <- do_op(q, type = "code_delete", id = co)$q
  expect_false(co %in% names(g$map) || co %in% c(g$code_links$from, g$code_links$to, g$links$from_code, g$links$to_code))
  # Fusionar lleva las relaciones al otro código, sin repetidas ni consigo mismo.
  m <- do_op(q, type = "code_merge", id = ph, to = co)$q
  expect_false(ph %in% c(m$code_links$from, m$code_links$to)); expect_false(any(m$code_links$from == m$code_links$to))
  # Recolocar no encima ninguna caja.
  lay <- quali_map_layout(q, names(q$codes)); xy <- do.call(rbind, lay)
  for (i in 2:nrow(xy)) for (j in 1:(i - 1)) expect_true(abs(xy[i, 1] - xy[j, 1]) >= 200 || abs(xy[i, 2] - xy[j, 2]) >= 50)
  # Un código con escala no arrastra la relación si no se pidió.
  s <- quali_scope(q, quali_analysis_defaults())
  expect_false(id_of(q, "Intensidad") %in% unlist(quali_relation_pairs(s)[c("from", "to")]))
  # Las curvas empiezan y acaban fuera de las cajas.
  z <- quali_map_curve(c(100, 100), c(400, 100), c(w = 90, h = 32), c(w = 90, h = 32), 26)
  expect_gte(z[1, 1], 145); expect_lte(z[3, 1], 355)
})

test_that("un proyecto de cuali.01 se abre con lo nuevo vac\u00edo", {
  q <- quali_example()
  old <- q; old$links <- old$links[c("id", "from", "to", "type", "memo")]; old$code_links <- NULL; old$map <- NULL
  old$analysis <- list(scope = "started", compare = TRUE, group = "Curso", freq = TRUE)
  v <- quali_validate(old)
  expect_equal(nrow(v$links), nrow(q$links)); expect_true(all(v$links$from_code == ""))
  expect_equal(nrow(v$code_links), 0); expect_length(v$map, 0)
  expect_equal(quali_analysis_options(v$analysis)$doc_status, "coded")
})

test_that("se proponen los datos identificativos y no las palabras corrientes", {
  q <- quali_project()
  q <- do_op(q, type = "doc_add", name = "A", text = paste("E: Hola, \u00bfqu\u00e9 tal, Ana Mar\u00eda?", "Ana Mar\u00eda: Bien. Bueno, vivo en Alcal\u00e1 de Henares con Luis. Luis trabaja en Correos.",
    "Ana Mar\u00eda: Mi correo es ana.maria@correo.es y mi tel\u00e9fono el 612 34 56 78. DNI 12345678Z. Pues bueno, en 2024 cambi\u00e9.", "Entrevistadora: Gracias.", "Entrevistadora: Adi\u00f3s.", sep = "\n"))$q
  d <- quali_find_identifiers(q)
  k <- stats::setNames(d$kind, d$text)
  expect_equal(k[["Ana Mar\u00eda"]], "speaker"); expect_equal(k[["Alcal\u00e1 de Henares"]], "name"); expect_equal(k[["Luis"]], "name")
  expect_equal(k[["ana.maria@correo.es"]], "email"); expect_equal(k[["612 34 56 78"]], "phone"); expect_equal(k[["12345678Z"]], "id")
  expect_false(any(c("Bueno", "Bien", "Pues", "E", "Entrevistadora", "Gracias", "Hola") %in% d$text))
  expect_equal(d$n[d$text == "Luis"], 2)
  expect_equal(quali_aliases(q, d, "labels")[1], "[Participante 1]")
  fi <- quali_aliases(q, d, "fictional"); expect_false(any(duplicated(fi))); expect_match(fi[d$kind == "email"], "^\\[Correo")
  expect_equal(nrow(quali_find_identifiers(quali_project())), 0)
})

test_that("al seudonimizar, los segmentos siguen sobre el mismo texto", {
  q <- quali_example()
  before <- mapply(function(d, a, b) substr(q$docs[[d]]$text, a + 1, b), q$segments$doc, q$segments$start, q$segments$end)
  p <- list(list(from = "Luc\u00eda", to = "[Participante 1]"), list(from = "Marcos", to = "X"), list(from = "Aitana", to = "Mar\u00eda del Carmen"), list(from = "Diego", to = "D"),
            list(from = "Ella me escucha", to = "Me o\u00edda"), list(from = "beca", to = "ayuda"))
  r <- do_op(q, type = "pseudonymize", pairs = p)$q
  after <- mapply(function(d, a, b) substr(r$docs[[d]]$text, a + 1, b), r$segments$doc, r$segments$start, r$segments$end)
  swap <- function(x) quali_replace_terms(x, vapply(p, `[[`, "", "from"), vapply(p, `[[`, "", "to"))$text
  expect_equal(unname(after), unname(vapply(before, swap, "")))
  all <- paste(unlist(rapply(r, as.character, how = "unlist")), collapse = " ")
  expect_false(grepl("Luc\u00eda|Marcos|Aitana|Diego|\\bbeca\\b", all)); expect_true(grepl("Dinero y becas", all))
  expect_equal(r$docs[[1]]$name, "Entrevista 1 ([Participante 1])")
  # Palabras enteras, el término más largo primero y sin sustituir lo sustituido.
  expect_equal(quali_replace_terms("Ana, Anabel y ANA. Ana Mar\u00eda", c("Ana", "Ana Mar\u00eda", "Bea"), c("Bea", "Eva", "Z"))$text, "Bea, Anabel y Bea. Eva")
  # Un límite dentro del nombre se lleva al borde del nuevo.
  t1 <- do_op(quali_project(), type = "doc_add", name = "A", text = "Dice Ana Mar\u00eda que no.")$q
  t1 <- do_op(t1, type = "segment_code", doc = "d1", start = 9, end = 21, new_code = "K")$q
  t2 <- do_op(t1, type = "pseudonymize", pairs = list(list(from = "Ana Mar\u00eda", to = "P")))$q
  expect_equal(substr(t2$docs$d1$text, t2$segments$start + 1, t2$segments$end), "P que no")
  bad(do_op(q, type = "pseudonymize", pairs = list(list(from = "a", to = ""))), "pseudo")
  # La tabla de equivalencias no está en el proyecto.
  hub <- quali_hub(); on.exit(quali_hub_close(hub)); quali_hub_set(hub, q)
  shiny::testServer(function(input, output, session) quali_server(input, output, session, hub), {
    session$setInputs(cq_find = list(nonce = 1))
    session$setInputs(cq_pseudo = list(pairs = p[1:2], nonce = 1))
    key <- utils::read.csv2({ session$setInputs(cq_prepare = list(what = "key", name = "k.csv", nonce = "1")); output$cq_file }, fileEncoding = "UTF-8-BOM")
    expect_equal(key$Original, c("Luc\u00eda", "Marcos"))
    expect_false(grepl("Luc\u00eda", paste(unlist(hub$q()), collapse = " ")))
  })
})

seg_text <- function(q) stats::setNames(vapply(seq_len(nrow(q$segments)), function(i)
  substr(q$docs[[q$segments$doc[i]]]$text, q$segments$start[i] + 1, q$segments$end[i]), ""), q$segments$id)

test_that("al corregir un texto codificado, los segmentos siguen en su sitio", {
  q <- quali_example(); d <- names(q$docs)[1]; old <- seg_text(q); tx <- q$docs[[d]]$text
  new <- sub("Me acuesto", "Yo me acuesto", sub("fatal", "muy fatal", tx, fixed = TRUE), fixed = TRUE)
  r <- quali_apply(q, list(type = "doc_update", id = d, text = paste0("L\u00ednea nueva\n", new)))$q
  now <- seg_text(r)
  expect_equal(names(now), names(old))
  expect_equal(unname(now[1]), sub("Me acuesto", "Yo me acuesto", old[[1]])); expect_equal(now[-c(1, 4)], old[-c(1, 4)])
  expect_match(now[[4]], "est\u00f3mago muy fatal")
  # Cambios al azar: aplicar las diferencias reconstruye el texto nuevo.
  set.seed(3)
  for (k in 1:40) {
    w <- strsplit(tx, " ")[[1]]; w[sample(length(w), 5)] <- sample(c("X", "", "Y Z", "\u00f1u."), 5, TRUE); b <- quali_clean_text(paste(w, collapse = " "))
    h <- quali_text_diff(tx, b); out <- ""; at <- 0
    for (i in seq_len(nrow(h))) { out <- paste0(out, substr(tx, at + 1, h$a0[i]), substr(b, h$b0[i] + 1, h$b1[i])); at <- h$a1[i] }
    expect_identical(paste0(out, substr(tx, at + 1, nchar(tx))), b)
  }
  # Borrar un segmento entero pide confirmaci\u00f3n.
  gone <- sub(old[[2]], "", tx, fixed = TRUE)
  e <- tryCatch(quali_apply(q, list(type = "doc_update", id = d, text = gone)), comet_quali = identity)
  expect_equal(e$key, "quali.err_text_lost"); expect_equal(e$n, 1)
  expect_equal(nrow(quali_apply(q, list(type = "doc_update", id = d, text = gone, force = TRUE))$q$segments), nrow(q$segments) - 1)
})

test_that("se busca en todos los documentos y se codifica lo encontrado", {
  q <- quali_example()
  s <- quali_search(q, "exam*, beca")
  expect_true(all(grepl("exam|ex\u00e1m|beca", s$text, ignore.case = TRUE)))
  for (i in seq_len(nrow(s))) {
    expect_identical(substr(q$docs[[s$doc[i]]]$text, s$start[i] + 1, s$end[i]), s$text[i])
    h <- as.integer(strsplit(strsplit(s$hits[i], " ")[[1]][1], "-")[[1]])
    expect_match(tolower(substr(s$text[i], h[1] + 1, h[2])), "^(ex\u00e1?a?m|beca)")
  }
  expect_false(any(grepl("^[A-Z][a-z]*: ", s$text)))
  expect_gt(nrow(quali_search(q, "exam*", "word")), 3); expect_equal(nrow(quali_search(q, "zzz")), 0)
  expect_gt(nrow(quali_search(q, "ex\u00e1menes")), nrow(quali_search(q, "ex\u00e1menes", skip = "E")))
  r <- quali_apply(q, list(type = "segments_code", new_code = "Ex\u00e1menes", items = lapply(seq_len(nrow(s)), function(i) as.list(s[i, ]))))
  expect_equal(sum(r$q$codings$code == r$id), nrow(s))
})

test_that("res\u00famenes, diario y citas siguen a sus casos y c\u00f3digos", {
  q <- quali_example(); d <- names(q$docs); ap <- function(...) q <<- quali_apply(q, list(...))$q
  top <- quali_tree(q); top <- top$id[top$depth == 0]
  ap(type = "summary_set", case = "p:P001", code = top[1], text = "Uno"); ap(type = "summary_set", case = "p:P002", code = top[1], text = "Dos")
  # Los dos documentos pasan a ser de la misma persona: los res\u00famenes se unen.
  ap(type = "doc_update", id = d[2], participant = "P001")
  expect_equal(q$summaries$text, "Uno\nDos"); expect_true(quali_multi(q))
  ap(type = "case_rename", case = "p:P001", participant = "Ana"); expect_equal(q$summaries$case, "p:Ana")
  expect_equal(unname(vapply(q$docs[1:2], `[[`, "", "participant")), c("Ana", "Ana"))
  ap(type = "case_attr", case = "p:Ana", name = "Edad", value = "30"); expect_equal(q$docs[[2]]$attrs$Edad, "30")
  ap(type = "code_merge", id = top[1], to = top[2]); expect_equal(q$summaries$code, top[2])
  r <- quali_run(q, list(freq = FALSE, matrix = FALSE, segments = FALSE, summary = TRUE)); expect_equal(r$items[[1]]$type, "table")
  expect_match(r$items[[1]]$data$c1[1], "Uno Dos")
  z <- quali_pseudonymize(q, list(list(from = "Ana", to = "[P1]"))); expect_equal(z$summaries$case, "p:[P1]"); expect_true(z$summaries$case %in% quali_case_of(z))
  ap(type = "code_delete", id = top[2]); expect_equal(nrow(q$summaries), 0)
  ap(type = "diary_add", text = "Primera"); id <- names(q$diary); expect_match(q$diary[[1]]$created, "^20")
  ap(type = "diary_update", id = id, text = "Cambio"); expect_true(nzchar(q$diary[[1]]$edited))
  expect_identical(quali_validate(q)$diary, q$diary)
  ap(type = "diary_delete", id = id); expect_length(q$diary, 0)
  q <- quali_example(); s <- q$segments$id[2]
  q <- quali_apply(q, list(type = "segment_quote", id = s, on = TRUE))$q
  r <- quali_run(q, list(freq = FALSE, matrix = FALSE, segments = FALSE, quotes = TRUE))
  expect_equal(r$items[[1]]$groups[[1]]$rows$name, "P001, Entrevista 1 (Luc\u00eda)")
})

test_that("los tipos de relaci\u00f3n tienen ficha, se fusionan y se dividen", {
  q <- quali_example(); ty <- names(q$link_types); cause <- ty[3]; ease <- ty[4]
  q <- quali_apply(q, list(type = "link_type_update", id = cause, definition = "A antecede a B", memo = "m1"))$q
  own <- c(q$links$id[q$links$type == cause], q$code_links$id[q$code_links$type == cause])
  r <- quali_apply(q, list(type = "link_type_split", id = cause, parts = list(list(name = "Agrava", links = own[c(1, length(own))]))))$q
  new <- setdiff(names(r$link_types), ty)
  expect_equal(r$link_types[[new]]$name, "Agrava"); expect_equal(sum(r$links$type == new), 1); expect_equal(sum(r$code_links$type == new), 1)
  n <- nrow(q$links)
  m <- quali_apply(q, list(type = "link_type_merge", id = cause, to = ease))$q
  expect_false(cause %in% names(m$link_types)); expect_equal(nrow(m$links), n); expect_equal(m$link_types[[ease]]$memo, "m1")
  # Al fusionar no quedan relaciones repetidas.
  q$links <- rbind(q$links, transform(q$links[1, ], id = "l999", type = ease))
  expect_equal(nrow(quali_apply(q, list(type = "link_type_merge", id = cause, to = ease))$q$links), n)
  p <- quali_apply(q, list(type = "link_place", id = q$links$id[1], dx = 30, dy = -12))$q
  expect_equal(p$links$dx[1], 30); expect_equal(quali_validate(p)$links$dy[1], -12)
  expect_true(is.na(quali_apply(p, list(type = "link_place", id = q$links$id[1]))$q$links$dx[1]))
})

test_that("se importa el libro de c\u00f3digos de otro proyecto y los atributos de una base", {
  q <- quali_example(); r <- quali_import_codebook(quali_project(), q)
  expect_equal(c(r$codes, r$same), c(length(q$codes), 0)); expect_equal(nrow(r$q$segments), 0)
  expect_equal(vapply(r$q$codes, function(k) k$name, "", USE.NAMES = FALSE), vapply(quali_tree(q)$id, function(i) q$codes[[i]]$name, "", USE.NAMES = FALSE))
  r2 <- quali_import_codebook(r$q, q); expect_equal(c(r2$codes, r2$types, r2$same), c(0, 0, length(q$codes)))
  kid <- Filter(function(k) nzchar(k$parent), q$codes)[[1]]
  expect_equal(quali_import_codebook(quali_project(), q, kid$id, FALSE)$codes, 2)
  # Lo que ya est\u00e1 escrito no se cambia.
  x <- r$q; i <- names(x$codes)[1]; x$codes[[i]]$definition <- "M\u00eda"; expect_equal(quali_import_codebook(x, q)$q$codes[[i]]$definition, "M\u00eda")
  ds <- example_dataset(); a <- quali_import_attributes(q, ds, "id", c("sexo", "ansiedad_pre"))
  expect_equal(a$matched, 4); expect_equal(a$q$attributes$type[a$q$attributes$name == "ansiedad_pre"], "number")
  expect_equal(as.numeric(a$q$docs[[1]]$attrs$ansiedad_pre), ds$data$ansiedad_pre[ds$data$id == "P001"])
  e <- tryCatch(quali_import_attributes(quali_project(), ds, "id", "sexo"), comet_quali = identity); expect_equal(e$key, "quali.err_no_participants")
})

test_that("los documentos codificados se exportan con el nombre y el color de cada c\u00f3digo", {
  q <- quali_example(); q$segments$memo[1] <- "Nota <1> & m\u00e1s"
  f <- tempfile(fileext = ".html"); quali_export_documents(q, f, "html", memos = TRUE)
  h <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_equal(lengths(regmatches(h, gregexpr("<section", h))), 3)
  expect_equal(lengths(regmatches(h, gregexpr("class=\"qd-tag\"", h))), nrow(q$codings)); expect_match(h, "Intensidad: Alta"); expect_match(h, "Nota &lt;1&gt; &amp; m\u00e1s", fixed = TRUE)
  for (cm in c(FALSE, TRUE)) {
    f <- tempfile(fileext = ".docx"); quali_export_documents(q, f, "docx", comments = cm, memos = TRUE)
    d <- tempfile(); utils::unzip(f, exdir = d)
    x <- xml2::read_xml(file.path(d, "word", "document.xml"))
    # Entra todo el texto, sin perder ni repetir nada.
    all <- gsub("[[:space:]]", "", xml2::xml_text(x))
    if (cm) {
      for (i in unique(q$segments$doc)) expect_true(grepl(gsub("[[:space:]]", "", q$docs[[i]]$text), all, fixed = TRUE))
      k <- xml2::read_xml(file.path(d, "word", "comments.xml"))
      expect_length(xml2::xml_find_all(k, "//w:comment"), nrow(q$segments))
      expect_length(xml2::xml_find_all(x, "//w:commentRangeEnd"), nrow(q$segments)); expect_length(xml2::xml_find_all(x, "//w:commentRangeStart"), nrow(q$segments))
    } else expect_match(all, "[Intensidad:Alta]", fixed = TRUE)
  }
})

test_that("las figuras guardan su tama\u00f1o y contar por participantes solo cambia si alguno tiene varios documentos", {
  q <- quali_example()
  o <- list(freq = TRUE, matrix = FALSE, segments = FALSE, line = TRUE, map = TRUE, unit = "participant", plots = list("Mapa de c\u00f3digos" = list(w = 9, h = 5)))
  r <- quali_run(q, o); p <- Filter(function(i) i$type == "plot", r$items)
  expect_equal(p[[1]]$width, 9); expect_true(p[[1]]$resizable); expect_match(r$items[[1]]$columns[[2]]$title, "Documentos")
  q$docs[[2]]$participant <- "P001"
  r <- quali_run(q, o); expect_match(r$items[[1]]$columns[[2]]$title, "Participantes"); expect_equal(quali_run(q, o)$items[[1]]$data$units[[1]][1], 2)
})

test_that("el manual de QUALIA tiene los mismos cap\u00edtulos en los dos idiomas", {
  es <- manual_index("es", "quali"); en <- manual_index("en", "quali")
  expect_equal(vapply(es, `[[`, "", "id"), vapply(en, `[[`, "", "id"))
  for (l in c("es", "en")) for (ch in manual_index(l, "quali")) expect_gt(nchar(manual_chapter_html(ch$id, l, book = "quali")), 400)
})

test_that("los estilos y programas de las dos ventanas llevan la marca de su contenido", {
  # Sin ella, tras actualizar, el navegador mezcla archivos de dos versiones.
  for (ui in list(app_ui("es"), quali_ui("es"))) {
    html <- paste(as.character(htmltools::renderTags(ui)$head), as.character(ui))
    own <- unique(unlist(regmatches(html, gregexpr('comet-www/[a-z]+\\.(js|css)[^"]*', html))))
    expect_gte(length(own), 2)
    expect_true(all(grepl("\\?v=[0-9a-f]{10}$", own)), info = paste(own, collapse = " "))
  }
})

test_that("el proyecto lleva QUALIA en cuanto se hace algo en \u00e9l, y al abrirlo se abre su ventana", {
  q <- quali_project("en"); expect_true(quali_is_empty(q)); expect_true(quali_is_empty(NULL))
  for (op in list(list(type = "attr_add", name = "Edad", kind = "number"), list(type = "diary_add", text = "Nota"), list(type = "memo", memo = "x"),
                  list(type = "link_type_add", name = "Causa"), list(type = "code_add", name = "K"), list(type = "doc_add", name = "D", text = "Texto"))) {
    r <- quali_apply(q, op)$q
    expect_false(quali_is_empty(r), info = op$type)
    f <- tempfile(fileext = ".comet"); save_project(f, NULL, quali = r); expect_false(quali_is_empty(read_project(f)$quali), info = op$type)
  }
  sent <- character(0)
  shiny::testServer(app_server, {
    session$sendCustomMessage <- function(type, message) sent <<- c(sent, type)
    f <- tempfile(fileext = ".comet"); save_project(f, NULL)
    session$setInputs(project_file = data.frame(name = "a.comet", datapath = f)); expect_false("cq-open" %in% sent)
    save_project(f, NULL, quali = quali_example())
    session$setInputs(project_file = data.frame(name = "b.comet", datapath = f)); session$flushReact(); expect_true("cq-open" %in% sent)
  })
})
