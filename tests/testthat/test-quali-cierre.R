# Cierre inesperado al deshacer en QUALIA hasta el principio (0.2.4) y flechas del mapa (0.2.5).
valido <- function(q) {
  expect_false(is.null(quali_validate(q)))
  expect_silent(quali_is_empty(q))
  expect_type(quali_state(q), "list")
}

test_that("deshacer hasta el principio deja un proyecto vacío válido", {
  hub <- quali_hub(); on.exit(quali_hub_close(hub))
  shiny::isolate({
    quali_hub_commit(hub, quali_example())
    id <- names(hub$q()$codes)[1]
    quali_hub_commit(hub, quali_apply(hub$q(), list(type = "code_delete", id = id))$q)
    while (quali_hub_history(hub, "undo")) valido(hub$q())
    expect_true(quali_is_empty(hub$q()))
    expect_false(quali_hub_history(hub, "undo"))
    while (quali_hub_history(hub, "redo")) valido(hub$q())
    expect_length(hub$q()$docs, length(quali_example()$docs))
    expect_false(id %in% names(hub$q()$codes))
  })
})

test_that("cambios al azar en QUALIA: deshacer y rehacer devuelven siempre los mismos estados", {
  set.seed(25)
  pick <- function(x) if (length(x)) x[sample.int(length(x), 1)] else "nada"
  for (rep in 1:4) {
    hub <- quali_hub()
    shiny::isolate({
      quali_hub_commit(hub, quali_example()); seen <- list(hub$q())
      for (k in 1:40) {
        q <- hub$q(); code <- function() pick(names(q$codes))
        op <- switch(sample.int(14, 1),
          list(type = "code_delete", id = code()), list(type = "code_merge", id = code(), to = code()), list(type = "code_move", id = code(), parent = code()),
          list(type = "code_add", name = paste("Nuevo", k), parent = ""), list(type = "segment_delete", id = pick(q$segments$id)),
          list(type = "map_add", ids = names(q$codes)), list(type = "map_remove", ids = code()), list(type = "map_layout"),
          list(type = "code_link_add", from = code(), to = code(), link_type = pick(names(q$link_types))),
          list(type = "code_link_place", id = pick(q$code_links$id), dx = stats::rnorm(1, 0, 90), dy = stats::rnorm(1, 0, 90)),
          list(type = "code_link_update", id = pick(q$code_links$id), reverse = TRUE), list(type = "code_link_delete", id = pick(q$code_links$id)),
          list(type = "link_type_delete", id = pick(names(q$link_types))), list(type = "link_delete", id = pick(q$links$id)))
        r <- tryCatch(quali_apply(q, op)$q, comet_quali = function(e) NULL)
        if (is.null(r) || identical(r, q)) next
        quali_hub_commit(hub, r); seen <- c(seen, list(r)); valido(r)
      }
      n <- length(seen)
      for (i in rev(seq_len(n - 1))) { quali_hub_history(hub, "undo"); expect_identical(quali_state(hub$q()), quali_state(seen[[i]])) }
      quali_hub_history(hub, "undo"); expect_true(quali_is_empty(hub$q()))
      while (quali_hub_history(hub, "redo")) {}
      expect_identical(quali_state(hub$q()), quali_state(seen[[n]]))
      if (length(hub$q()$map)) expect_s3_class(quali_map_plot(hub$q())$plot, "ggplot")
    })
    quali_hub_close(hub)
  }
})

test_that("un error en un observador no cierra la sesión", {
  s <- structure(new.env(), class = "ShinySession")
  s$closed <- FALSE; s$unhandledError <- function(e, close = TRUE) s$closed <- TRUE
  expect_true(session_keep_alive(s, function() "es"))
  expect_message(s$unhandledError(simpleError("prueba")), "Error interno: prueba")
  expect_false(s$closed)
  expect_match(tr("app.internal_error", "es", error = "prueba"), "COMET sigue abierto.*prueba")
})

test_that("las flechas del mapa se mueven y conservan la curva", {
  q <- quali_example()
  l <- q$code_links; expect_gt(nrow(l), 0); expect_true(all(is.na(l$dx)))
  id <- l$id[1]; a <- l$from[1]; b <- l$to[1]
  mid <- function(q) {
    z <- quali_map_curve(q$map[[a]], q$map[[b]], quali_map_box(q$codes[[a]]$name), quali_map_box(q$codes[[b]]$name), 26,
                         unlist(q$code_links[q$code_links$id == id, c("dx", "dy")]))
    (z[1, ] + 2 * z[2, ] + z[3, ]) / 4
  }
  p <- (q$map[[a]] + q$map[[b]]) / 2; u <- q$map[[b]] - q$map[[a]]; u <- u / sqrt(sum(u^2)); n <- c(-u[2], u[1])
  m <- quali_apply(q, list(type = "code_link_place", id = id, dx = 12, dy = 70))$q
  if (all(p + 12 * u + 70 * n > 10)) expect_equal(unname(mid(m)), unname(p + 12 * u + 70 * n), tolerance = .01)
  # Al invertirla, la curva sigue en el mismo lado.
  r <- quali_apply(m, list(type = "code_link_update", id = id, reverse = TRUE))$q
  expect_equal(unlist(r$code_links[r$code_links$id == id, c("dx", "dy")], use.names = FALSE), c(-12, -70))
  # Se guarda, se quita y se puede leer de un proyecto anterior.
  expect_equal(quali_validate(m)$code_links, m$code_links)
  expect_true(is.na(quali_apply(m, list(type = "code_link_place", id = id))$q$code_links$dx[1]))
  expect_true(all(is.na(quali_apply(m, list(type = "map_layout"))$q$code_links$dy)))
  old <- m; old$code_links <- old$code_links[c("id", "from", "to", "type", "memo")]
  expect_equal(quali_validate(old)$code_links, q$code_links)
  expect_s3_class(quali_map_plot(m)$plot, "ggplot")
})
