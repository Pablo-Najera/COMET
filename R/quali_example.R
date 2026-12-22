# Proyecto cualitativo de ejemplo: cuatro entrevistas ficticias, escritas para
# COMET, sobre la ansiedad ante los exámenes. Los participantes P001 a P004
# están también en los datos de ejemplo (example_dataset()), para probar la
# unión de las dos bases. La última entrevista queda sin codificar.

#' Proyecto cualitativo de ejemplo
#'
#' Cuatro entrevistas ficticias (en español) con un libro de códigos y tres de
#' ellas codificadas.
#' @export
quali_example <- function() {
  read <- function(f) quali_read_document(system.file("extdata", "cualitativo", f, package = "comet"))
  q <- quali_project("es")
  do <- function(...) { r <- quali_apply(q, list(...)); q <<- r$q; r$id }
  do(type = "attr_add", name = "Curso", kind = "text")
  do(type = "attr_add", name = "Edad", kind = "number")
  doc <- function(name, file, part, curso, edad) do(type = "doc_add", name = name, text = read(file), participant = part,
                                                     attrs = list(Curso = curso, Edad = edad))
  d1 <- doc("Entrevista 1 (Luc\u00eda)", "lucia.txt", "P001", "Primero", "18")
  d2 <- doc("Entrevista 2 (Marcos)", "marcos.txt", "P002", "Tercero", "21")
  d3 <- doc("Entrevista 3 (Aitana)", "aitana.txt", "P003", "Tercero", "22")
  d4 <- doc("Entrevista 4 (Diego)", "diego.txt", "P004", "Primero", "24")
  code <- function(name, parent = "", def = "", levels = NULL) do(type = "code_add", name = name, parent = parent, definition = def, levels = levels)
  ans <- code("Manifestaciones", def = "C\u00f3mo se expresa la ansiedad ante los ex\u00e1menes.")
  phy <- code("F\u00edsicas", ans, "S\u00edntomas corporales: sue\u00f1o, est\u00f3mago, palpitaciones, temblor, cansancio.")
  cog <- code("Cognitivas", ans, "Pensamientos de preocupaci\u00f3n o de fracaso, bloqueo y rumiaci\u00f3n.")
  pre <- code("Fuentes de presi\u00f3n", def = "Lo que la persona identifica como origen de la presi\u00f3n.")
  fam <- code("Familia", pre, "Expectativas de la familia o miedo a decepcionarla.")
  mon <- code("Dinero y becas", pre, "Beca, matr\u00edcula o necesidad de trabajar.")
  tea <- code("Profesorado", pre, "Forma de evaluar y trato del profesorado.")
  cop <- code("Afrontamiento", def = "Lo que hace para manejar la ansiedad.")
  soc <- code("Apoyo social", cop, "Busca a otras personas para hablar, estudiar o pedir ayuda.")
  pla <- code("Planificaci\u00f3n", cop, "Organiza el estudio o el tiempo.")
  avo <- code("Evitaci\u00f3n", cop, "Deja de estudiar o se distrae para no pensar en ello.")
  int <- code("Intensidad", def = "Intensidad del malestar que expresa el segmento.", levels = c("Baja", "Media", "Alta"))
  do(type = "code_update", id = phy, include = "La persona nombra una sensaci\u00f3n o un cambio en el cuerpo.",
     exclude = "Pensamientos sobre el examen (van en Cognitivas).", example = "\u00abMe temblaban las manos y me faltaba el aire.\u00bb")
  seg <- function(d, text, codes, value = NA, memo = "") {
    pos <- regexpr(text, q$docs[[d]]$text, fixed = TRUE)
    if (pos < 0) stop("No est\u00e1 en el texto: ", text)
    id <- NULL
    for (k in codes) id <- do(type = "segment_code", doc = d, start = pos - 1L, end = pos - 1L + nchar(text), code = k,
                              value = if (k == int) value else NA, memo = memo)
    id
  }
  s1 <- seg(d1, "no duermo igual. Me acuesto y empiezo a darle vueltas a todo lo que me queda por estudiar", c(phy, cog, int), 2)
  s2 <- seg(d1, "que no me va a dar tiempo, que voy a suspender", cog)
  s3 <- seg(d1, "mis padres se van a llevar un disgusto. Ellos han hecho mucho esfuerzo para que yo estudie aqu\u00ed y siento que les fallo", fam,
            memo = "La culpa aparece ligada al esfuerzo econ\u00f3mico de la familia. \u00bfC\u00f3digo propio?")
  seg(d1, "el est\u00f3mago fatal. Hay d\u00edas que no puedo ni desayunar. Y el coraz\u00f3n a mil cuando reparten el examen", c(phy, int), 3)
  s5 <- seg(d1, "Llamo a mi hermana. Ella me escucha y me dice que respire", soc)
  seg(d1, "Me hago un calendario con todo lo que tengo que repasar cada d\u00eda", pla)
  s7 <- seg(d2, "Me pongo un poco nervioso el d\u00eda antes, pero es un nervio que me viene bien para concentrarme", c(cog, int), 1)
  seg(d2, "Empec\u00e9 a estudiar con dos compa\u00f1eros. Nos explicamos los temas unos a otros", soc)
  seg(d2, "divido el temario en partes peque\u00f1as, as\u00ed no lo veo como una monta\u00f1a", pla)
  s9 <- seg(d2, "Hay profesores que dejan claro lo que van a preguntar y otros que juegan a pillarte", tea)
  seg(d2, "La presi\u00f3n me la pongo yo, por la beca. Si no apruebo, la pierdo", mon)
  s11 <- seg(d3, "Me ha pasado de quedarme en blanco delante del papel y no poder escribir ni mi nombre", c(cog, int), 3)
  s12 <- seg(d3, "Me temblaban las manos y me faltaba el aire. Pens\u00e9 que me iba a desmayar", c(phy, int), 3)
  s13 <- seg(d3, "durante semanas no abr\u00ed los apuntes. Si no estudiaba, no ten\u00eda que pensar en ello", avo)
  s14 <- seg(d3, "Me escuch\u00f3 sin juzgarme y me acompa\u00f1\u00f3 al servicio de psicolog\u00eda", c(soc, tea))
  s15 <- seg(d3, "La beca exige aprobar casi todo y no puedo permitirme otro a\u00f1o. Es lo que m\u00e1s me quita el sue\u00f1o", c(mon, int), 3)
  cause <- do(type = "link_type_add", name = "Provoca", directed = TRUE)
  ease <- do(type = "link_type_add", name = "Alivia", directed = TRUE)
  link <- function(a, b, t, ca = "", cb = "") do(type = "link_add", from = a, to = b, link_type = t, from_code = ca, to_code = cb)
  link(s3, s2, cause); link(s5, s1, ease, soc, cog); link(s12, s13, cause, phy, avo); link(s11, s12, "r2", cog, phy); link(s14, s13, ease, soc, avo)
  # Mapa: la interpretación. Las relaciones entre segmentos son su respaldo.
  places <- list(c(fam, 130, 60), c(mon, 130, 170), c(cog, 420, 60), c(phy, 420, 190), c(soc, 720, 60), c(avo, 720, 190))
  do(type = "map_place", places = lapply(places, function(p) list(id = p[1], x = p[2], y = p[3])))
  arrow <- function(a, b, t, memo = "") do(type = "code_link_add", from = a, to = b, link_type = t, memo = memo)
  arrow(fam, cog, cause); arrow(mon, cog, cause, "Lo dicen Marcos y Aitana, pero falta un segmento que una las dos cosas.")
  arrow(cog, phy, "r2"); arrow(phy, avo, cause); arrow(soc, cog, ease); arrow(soc, avo, ease)
  for (d in c(d1, d2, d3)) do(type = "doc_update", id = d, status = "coded")
  do(type = "doc_update", id = d4, status = "checked")
  q
}
