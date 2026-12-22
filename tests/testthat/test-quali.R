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
  bad(do_op(q, type = "doc_update", id = "d1", text = "otro"), "locked")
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
  all <- list(compare = TRUE, group = "Curso", cooc = TRUE, relations = TRUE, line = TRUE, codebook = TRUE, words = TRUE, cloud = TRUE,
              kwic = TRUE, term = "exam*", exclude_speakers = "E")
  for (l in c("es", "en")) {
    r <- quali_run(q, all, l)
    expect_false(any(vapply(r$items, `[[`, "", "type") %in% c("error", "note")))
    # Ningún texto sin traducir.
    expect_false(grepl("quali\\.", as.character(quali_render(r, utils::modifyList(default_settings(), list(lang = l))))))
  }
  r <- quali_run(q, all)
  t1 <- r$items[[1]]$data
  expect_equal(t1$n, c(6, 3, 4, 5, 1, 2, 2, 6, 3, 2, 1, 6))
  expect_equal(t1$units[[2]], c(2, 200 / 3))
  # Con los recuentos directos, una categoría sin segmentos propios tiene 0.
  expect_equal(quali_run(q, list(subcodes = FALSE))$items[[1]]$data$n[1], 0)
  # Donde coinciden dos códigos.
  phy <- names(q$codes)[vapply(q$codes, `[[`, "", "name") == "F\u00edsicas"]
  cog <- names(q$codes)[vapply(q$codes, `[[`, "", "name") == "Cognitivas"]
  z <- quali_run(q, list(codes = c(phy, cog), match = "all", freq = FALSE, matrix = FALSE))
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

test_that("la base tiene una fila por unidad y los no codificados son perdidos", {
  q <- quali_example()
  ds <- quali_dataset(q, "participant", c("presence", "n"))
  expect_equal(ds$data$participante, c("P001", "P002", "P003", "P004"))
  expect_equal(ds$data$intensidad_nivel, c(2.5, 1, 3, NA))
  expect_true(all(is.na(ds$data[4, grepl("_(p|n)$", names(ds$data))])))
  expect_equal(ds$vars$intensidad_p$measure, "nominal")
  expect_equal(ds$data$edad, c(18, 21, 22, 24))
  # Dos documentos de una persona: se suman; si uno no está codificado, perdido.
  q2 <- quali_apply(q, list(type = "doc_update", id = "d4", participant = "P001"))$q
  d2 <- quali_dataset(q2, "participant", "n")
  expect_equal(nrow(d2$data), 3); expect_true(is.na(d2$data$intensidad_n[1]))
  expect_equal(quali_dataset(quali_apply(q2, list(type = "doc_update", id = "d4", status = "coded"))$q, "participant", "n")$data$intensidad_n[1], 2)
  # Unión con otra base y actualización sin duplicar.
  m <- quali_merge(example_dataset(), ds, "id")
  expect_equal(m$matched, 4); expect_equal(nrow(m$ds$data), 120)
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
    expect_true("intensidad_nivel" %in% names(dataset()$data))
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
