# Cómo se añade un análisis

> **Términos.** *Análisis*: un procedimiento de un menú (`comet_analysis()`).
> *Módulo*: una parte de COMET con su propia ventana y su propio manual, como
> QUALIA (`comet_module()`, `list_modules()`); no es un análisis. *Extensión*: un
> paquete de R que añade análisis (`load_extensions()`). Usar cada palabra solo
> para lo suyo, también en el programa y en el manual.

Todos los análisis de COMET (los propios y los de extensiones) se definen
de la misma manera: una **declaración de opciones** y una **función de
cálculo**. La interfaz se construye sola a partir de la declaración.

## 1. Estructura de un análisis

```r
analysis_ejemplo <- function() {
  comet_analysis(
    id = "ejemplo",                                   # identificador único
    title = list(es = "Ejemplo", en = "Example"),
    menu = "descriptives",                            # grupo del menú (ver menu_groups())
    order = 10,                                       # orden dentro del grupo
    keywords = list(es = c("media", "riesgo relativo"),   # para el buscador
                    en = c("mean", "relative risk")),
    area = "analysis",                                # "analysis" o "visual"
    options = list(
      opt_variables("vars", list(es = "Variables", en = "Variables"),
                    measures = "continuous"),
      opt_variables("group", list(es = "Grupo", en = "Group"),
                    measures = c("nominal", "ordinal"), multiple = FALSE, required = FALSE),
      opt_section(list(es = "Estadísticos", en = "Statistics"), open = TRUE,
        opt_checkbox("mean", list(es = "Media", en = "Mean"), default = TRUE),
        opt_choice("ci", list(es = "Intervalo", en = "Interval"),
                   choices = list(none = list(es = "Ninguno", en = "None"),
                                  ci95 = list(es = "95 %", en = "95%"))),
        opt_number("trim", list(es = "Recorte", en = "Trim"), default = 0, min = 0, max = .5, step = .05)
      )
    ),
    run = function(data, options, ctx) {
      # data:    data.frame preparado con analysis_data(): perdidos como NA,
      #          nominales/ordinales como factores con sus etiquetas
      # options: lista con todas las opciones, ya validadas y completas
      # ctx:     list(dataset, lang, settings)
      tab <- data.frame(variable = options$vars,
                        mean = sapply(options$vars, function(v) mean(data[[v]], na.rm = TRUE)))
      results(
        result_table(
          tab,
          columns = list(
            res_col("variable", list(es = "Variable", en = "Variable"), "text"),
            res_col("mean", list(es = "Media", en = "Mean"), "number")
          ),
          title = list(es = "Resultados", en = "Results"),
          notes = list(list(es = "Nota de ejemplo.", en = "Example note."))
        )
      )
    }
  )
}
```

Tipos de opción: `opt_variables()`, `opt_checkbox()`, `opt_choice()`,
`opt_number()`, `opt_text()`, `opt_levels()` (categorías de una variable
elegida en otra opción), `opt_pick()` (elementos calculados a partir de otras
opciones, p. ej. los factores de un ANOVA), `opt_subscales()` (reparte los
elementos de otra opción en subescalas con nombre; valor: lista de
`list(name, items)`) y `opt_report()` (informe APA).
Se agrupan en `opt_section(kind, ...)`, con los tipos de sección comunes
(`section_kinds()`) o `"custom"` con etiqueta, y `opt_group()` (subsección).

`opt_slider()` es un deslizador con nombres en los extremos (p. ej., de "AFE"
a "AFC").

`opt_mixed()` son las tarjetas de los niveles de Modelos mixtos (véase «Modelos
mixtos»).

**Colocación de las opciones (0.2.5).** Basta declararlas en orden: `CometLayout`
(`comet.js`) coloca las visibles en dos columnas al dibujar el panel, al cambiar
qué opciones se ven y al cambiar el ancho. Las casillas van por parejas (si su
texto cabe en dos líneas); los campos (números, listas, elecciones, textos
cortos), por parejas si caben sin partirse; lo que queda solo ocupa la fila, y
las alternativas de una elección sola se ponen en una línea si caben. Para que
quede bien, conviene declarar juntas las opciones del mismo tipo (casillas con
casillas) y dejar las casillas generales al final de su sección.

**Opciones que solo se ven cuando aplican.** Cualquier opción, `opt_group()` u
`opt_section()` admite `show_if = function(v) ...`, con `v` los valores
actuales de las opciones; también se pueden declarar todas juntas en
`comet_analysis(conditions = list(id = function(v) ...))`. Reglas:

- Lo oculto conserva su valor (reaparece igual), pero no se aplica:
  `run_analysis()` le da su valor por defecto (`apply_visibility()`), y las
  variables obligatorias ocultas no se exigen.
- Un subgrupo o una sección sin opciones visibles se oculta; las secciones no
  cambian de sitio.
- El servidor calcula lo oculto (`option_visibility()`) y el navegador lo
  aplica al momento (mensaje `cm-visibility`; clase `cm-cond-hidden`), sin
  redibujar el panel. Cada elemento lleva su clave en `data-cm-key`.
- Ante la duda, no se oculta: solo lo que seguro no aplica (p. ej., la
  rotación en el AFC, la clave sin ítems de opción múltiple). Las condiciones
  sobre variables solo ocultan cuando ya hay variables elegidas que lo
  descartan.

Etiquetas y textos admiten `*cursiva*`, `~subíndice~` y `^superíndice^`.

Psicometría: `R/psychometrics.R` reúne lo común (puntuaciones de los ítems,
inversos, `check_subscales()`, coeficientes de fiabilidad).
Dimensionalidad: `R/dimensionality.R` (métodos) y `src/glasso.c` (lazo
gráfico en C, por velocidad; `glasso_fit_r()` es la misma versión en R para
comprobarla). Valores de referencia con EFAtools y EGAnet:
`dev-docs/validacion/referencia_dimensionalidad.R`.
Análisis factorial: `R/analysis_factor.R` (con lavaan), `R/factor_indices.R`
(FDI², *H*, ω…), `R/regularized.R` (regularizado: ML penalizada con lazo o MCP
sobre las cargas cruzadas; paso de tipo Newton con la información de Fisher y
descenso por coordenadas en `src/penalized.c`; trayectoria de λ con arranques
en caliente) y `R/ecfa.R` (ECFA: reglas de R² y de significación). El
regularizado admite ML, ULS y DWLS (policóricas y su Gamma con lavaan), con
el χ² corregido de Satorra-Bentler o escalado y desplazado (`reg_scaling()`),
el de Browne con ULS/DWLS sin corrección (`reg_browne()`), la red elástica
con α = posición / 100 (transición suave) y la rotación target del extremo
de mínima penalización (`reg_target_solution()`, con GPArotation). Se valida
con las condiciones de optimalidad (KKT) y, en la integración continua, con
lavaan: el AFC en el extremo de máxima penalización (cargas, χ² corregidos,
CFI y RMSEA con ML, MLR, ULS, ULSMV y WLSMV, también con ítems ordinales) y
el AFE con target en el de mínima. Convenciones de lavaan: N con ML; N − 1
con ULS y DWLS y en su RMSEA.

Supuestos: `assumption_row()` y `assumption_table()` reúnen todos los
contrastes de un análisis en una tabla con la nota común. El informe APA
(`apa_report()` o `report` de una tabla) se reúne al final de los resultados.

Elementos de resultados: `heading()`, `note()`, `error_message()` y
`result_table()` con columnas `res_col()` de formato `"text"`, `"integer"`,
`"number"`, `"number_nolead"` (sin cero inicial, p. ej. r) o `"p"` (valor p en
estilo APA). Los números se guardan sin formatear; el formato (decimales,
coma decimal) se aplica al mostrarlos.

## 2. Análisis de COMET

La estructura completa de los menús está en `R/catalog.R`. Los análisis aún
no programados se declaran con `planned()` y aparecen como "Próximamente".
Para programar uno:

1. Crear `R/analysis_<id>.R` con la función anterior, con el mismo `id`,
   menú y palabras clave que su entrada `planned()`.
2. Sustituir la entrada `planned()` de `R/catalog.R` por la llamada a la
   nueva función.
3. Añadir pruebas en `tests/testthat/` que comparen los resultados con valores
   de referencia (R, Jamovi, SPSS).

## 3. Extensiones

Una extensión es un paquete de R independiente que añade análisis. Contiene:

- `inst/comet/extension.yaml`:

  ```yaml
  name: irt
  title: {es: "Teoría de respuesta al ítem", en: "Item response theory"}
  version: 0.1.0
  register: comet_analyses
  ```

- Una función exportada (`comet_analyses` en el ejemplo) que devuelve una lista
  de objetos `comet::comet_analysis()`. Si un análisis usa un grupo de menú
  nuevo, se indica su título con `menu_title`.

COMET busca estos paquetes al arrancar y añade sus análisis a los menús.

## 4. Reproducibilidad

Cualquier análisis puede ejecutarse desde la consola con la misma función que
usa la interfaz:

```r
datos <- comet::example_dataset()
comet::run_analysis("descriptives", datos, list(vars = c("edad", "ansiedad_pre")))
```

La interfaz muestra este código si se activa *Opciones → Mostrar la sintaxis
de R*.

## 5. Cálculo en segundo plano

La aplicación calcula los análisis en un proceso de R aparte y persistente
(`comet_worker()`, en `R/worker.R`, con callr), de modo que la interfaz no se
bloquea y cada cálculo se puede cancelar (botón **Cancelar** en la cabecera
del análisis; tras cancelar queda una nota con **Calcular de nuevo**).

- Hay un proceso por sesión y, como mucho, un trabajo por análisis en la
  cola. Si se vuelve a pedir un análisis que se está calculando, el cálculo
  anterior se interrumpe y lo sustituye el nuevo.
- La función `run` de un análisis se ejecuta en ese proceso: ha de depender
  solo de sus argumentos (datos, opciones, idioma, ajustes), no del estado de
  la sesión de Shiny. El resultado vuelve al proceso principal, que es quien
  guarda las variables nuevas (`save`).
- El avance de los métodos largos se comunica igual que antes, con
  `make_progress()`; llega desde el proceso a la cabecera del análisis.
- La cancelación interrumpe el código de R al momento. Las llamadas a C
  actuales (`src/`) son cortas y se interrumpe entre ellas; una rutina en C
  larga debería llamar a `R_CheckUserInterrupt()` de vez en cuando. Si un
  cálculo no se detiene en 3 s, se cierra el proceso y se abre otro.
- Con `options(comet.background = FALSE)` (así se hace en las pruebas) o si el
  proceso no se puede iniciar, se calcula en el proceso principal.

## 6. Variables calculadas, transformaciones y filtro

En `R/transform.R` (motor) y `R/app_transform.R` (ventanas de la pestaña
Datos):

- **Calcular** (`compute_variable()`), **Recodificar** (`recode_variable()`),
  **Invertir ítems** (`reverse_items()`) y **Agrupar en intervalos**
  (`cut_variable()`) crean variables *vivas*: guardan su definición en
  `ds$vars[[v]]$derive` y `update_derived()` las recalcula cada vez que
  cambian los datos (la aplicación lo hace en `commit()`). Sus celdas no se
  editan. «Convertir en valores fijos» (`freeze_variable()`) quita la
  definición.
- Recodificar o invertir «en la misma variable» cambia los datos una vez
  (como en SPSS) y queda anotado en `ds$steps`.
- Las fórmulas y la condición del filtro son código de R, pero solo se
  aceptan las variables, constantes y las funciones de
  `formula_functions()` (`check_formula()`): abrir un proyecto ajeno no puede
  ejecutar código arbitrario.
- **Filtro** (`set_filter()`): `run_analysis()` pasa a los análisis solo los
  casos que lo cumplen, antepone una nota con la condición y el número de
  casos, y devuelve las variables que se guardan con un valor por caso de la
  base completa (vacío en los excluidos). Los análisis no tienen que hacer
  nada.
- La sintaxis que se muestra con cada análisis (`dataset_code()`) repite las
  transformaciones y el filtro (`transform_code()`).
- Transformar admite varias variables de origen: con una, el nombre de la
  nueva; con varias, un sufijo común (`suffix`). `check_new_names()` avisa
  de los nombres que ya existen antes de crear ninguna.
- El filtro de la ventana se guarda por filas (`ds$filter$rows`: variable,
  operador, valor y AND/OR/NOT); `filter_condition()` las convierte en la
  condición de R, combinándolas de arriba abajo.
- Las descripciones y ejemplos de las funciones de Calcular están en
  `formula_catalog()` (código) y en las traducciones (`formula_fn.*`).

## Segmentar, ponderar, reestructurar y combinar (0.2.8)

- **Segmentar y ponderar** (`R/cases.R`: `set_split()`, `set_weight()`) son
  propiedades de los datos, como el filtro (`ds$split`, `ds$weight`), y las
  aplica `run_analysis()`: los análisis no tienen que hacer nada.
  - Los pesos son de frecuencia: se repiten las filas antes de calcular, así
    que todo (también los exactos y los gráficos) sale como con la base
    completa. No se admiten decimales. Máximo: `max_weighted_cases`.
  - Con segmentación, `run` se llama una vez por grupo y `combine_split()`
    reúne los resultados (`layout`: `"groups"` o `"compare"`). Máximo:
    `max_split_groups`.
  - **Número de caso:** un análisis que muestre el número de fila debe usar
    `case_number(ctx, i)`, porque con filtro, segmentación o ponderación las
    filas que recibe no son las de la base. Con `ctx$weighted`, cada fila
    puede estar repetida.
- **Reestructurar y combinar** (`R/restructure.R`: `to_long()`, `to_wide()`,
  `merge_cases()`, `merge_variables()`) cambian la base entera. Las variables
  calculadas pasan a valores fijos y la operación queda en `ds$steps`. Los
  avisos van en el atributo `comet_notes` (claves de `restructure.*`) y los
  errores, de clase `comet_bad_restructure`, llevan también su clave.
- Las ventanas están en `R/app_restructure.R`.

**Decisiones estadísticas (0.2.8).** Por defecto, la opción mejor fundamentada, y la otra como opción: Levene del ANCOVA y del MANCOVA sobre los residuos (`levene_on`); VIF de la logística ponderado por el modelo (`vif_type`); ω de un AFC de un factor con cargas sin estandarizar (`omega_method`); χ² del AFE con ML con la corrección de Bartlett (`chisq_bartlett`); CFI, TLI y RMSEA robustos (`fit_version`). Valores de contraste con JASP y jamovi en `tests/testthat/test-v028.R`.

## Actualización automática

Con la opción «Actualizar los resultados automáticamente» desactivada,
`request()` (app_server.R) no calcula: marca el análisis como pendiente y
muestra el botón «Actualizar». Los cálculos que pide el usuario (Actualizar,
Calcular de nuevo, un análisis nuevo) se hacen siempre.

## Estilo de los gráficos y Visualización

- **Espacio de trabajo común:** los análisis y los gráficos de Visualización
  van a la misma lista (`ids$analysis`); las pestañas Análisis y
  Visualización solo cambian la cinta de botones (`ribbon_mode`, mensaje
  `cm-work-mode`). Los gráficos de Visualización se redimensionan
  arrastrando la esquina (`plot_resize`, que fija `viz_width` y `viz_height`).
- **Ajustes generales:** se aplican al momento (sin botón «Aplicar»); solo
  cuenta lo que cambia en cada control respecto a su valor anterior, para
  que el panel recién dibujado no deshaga los ajustes recordados.

- **Estilo global** (`R/plot_style.R`): letra, tamaño, tema, cuadrícula,
  leyenda, paleta de los grupos, relleno de una sola serie y color de las
  líneas de referencia. Se guarda en `settings$plot_style` (Opciones > Estilo
  de los gráficos, con vista previa) y se recuerda en el navegador.
  `run_analysis()` lo activa durante el cálculo: `theme_apa()` devuelve el
  tema del estilo y las escalas discretas de color y relleno usan su paleta
  (opciones `ggplot2.discrete.*`). En los gráficos de los análisis, usar
  `theme_apa()`, `style_fill()` y `style_accent()` en lugar de colores fijos.
- **Visualización** (`R/viz.R`, `R/viz_graphs.R`): cada gráfico es un
  análisis del área `visual` dado de alta con `viz_entry()` en el catálogo
  (mismo id, menú, orden y palabras clave). Su definición en `viz_defs()`
  tiene `variables`, `plot` (opciones propias), `conditions` y `run`, que
  devuelve figuras (`plot`, `x`, `y`, `legend`, `title`, `suffix`, `note`...).
  `viz_finish()` añade lo común: secciones «Títulos y ejes» y «Estilo»
  (cada elemento del estilo global se puede cambiar; «Estilo global» lo deja
  como está) y el tamaño en centímetros.

## Asistentes «¿Qué análisis hago?» y «¿Qué gráfico uso?»

Los dos asistentes (`R/assistant.R`) comparten el mecanismo: el usuario elige
un objetivo y variables, en cualquier orden, y asigna papeles (resultado,
grupos, medidas repetidas, predictores...), que se proponen solos según el
nivel de medida. Cada análisis o gráfico disponible tiene una **firma** en
`assistant_signatures()` o `assistant_signatures_visual()`: objetivos para los
que sirve, una frase con la pregunta que responde y `check(ctx)`, que devuelve
si encaja (con por qué y las opciones con las que se abre) o la razón por la
que no. Los compatibles se ofrecen con «Abrir con estas variables»; los
incompatibles del mismo objetivo, atenuados y con la razón. Sin objetivo, se
muestran solo los compatibles (excepto escalas y acuerdo, que se piden
expresamente).

**Al añadir un análisis o gráfico hay que añadir su firma**: una prueba de
`test-assistant.R` comprueba que todo lo disponible la tiene.

## Lista de variables de la sección Variables

Toda sección `opt_section("variables", ...)` con alguna `opt_variables()`
empieza con una lista compacta de las variables de la base
(`variable_list_ui()` en `R/app_ui.R`; comportamiento en
`inst/app/www/varlist.js`). Se seleccionan varias con Ctrl/Cmd o Mayús (y
Ctrl + A) y se llevan a las cajas arrastrando, con la flecha de cada caja o
con doble clic (a la primera caja compatible). Solo rellena las cajas
(selectize); el servidor no cambia. Una caja acepta una variable si la tiene
entre sus opciones, es decir, si su nivel de medida está entre los `measures`
de la opción; las rechazadas se indican bajo la lista. La lista sale plegada,
con un botón para desplegarla; el navegador recuerda si se dejó desplegada
(clase `cm-varlist-open` en `<html>`, clave `comet.varlist.open`).

## Identidad visual: colores, iconos y letras

- **Colores** (`comet.css`, variables `--cm-slate*` y `--cm-hi*`): gris
  pizarra como color principal (barra superior, iconos, foco, menús) y el
  amarillo institucional solo para resaltar: pestaña activa, barra lateral
  del análisis activo, selección en la hoja de datos (casillas, cabeceras y
  números de fila), botón de menú abierto y opción bajo el ratón.
- **Iconos** (`R/icons.R`, `inst/app/icons/*.svg`): SVG en línea con
  `cm_icon(nombre)`, que toman el color del texto. Casi todos son de Phosphor
  (estilo duotone, MIT); `boxplots`, `regression`, `irt-curve` y `cdm-bars`
  están dibujados para COMET con el mismo trazo (rejilla de 256, trazo 16,
  relleno al 20 %). El icono de cada grupo del menú está en `menu_icon()`;
  un grupo sin icono (extensión) recibe `puzzle-piece`. Para añadir uno:
  copiar el SVG (duotone) a `inst/app/icons/`.
- **Logo:** `comet-logo-white.png` en la barra oscura y `comet-logo.png`
  (letras oscuras) sobre fondo claro.
- **Letras** (`inst/app/www/vendor/fonts`, SIL OFL 1.1; `R/fonts.R`): la del
  programa (`settings$ui_font`: IBM Plex Sans, Atkinson Hyperlegible, Source
  Sans 3 o la del sistema) y la de los resultados y gráficos
  (`plot_style$font`, por defecto IBM Plex Sans; también Source Serif 4 y las
  del sistema). Las incluidas se registran al cargar el paquete en
  systemfonts para que ragg las use en los gráficos (`plot_family()`); los
  títulos de los resultados y el informe APA van con Source Serif 4.
  `comet.js` aplica las letras (variables CSS `--cm-font-ui` y
  `--cm-font-res`) con los ajustes guardados, antes de que responda el
  servidor.
- **Secciones de opciones:** todas salen plegadas, salvo Variables (no usar
  `open = TRUE` en `opt_section()`).

## Bifactor, segundo orden e invarianza de medida (Análisis factorial)

- `R/factor_structures.R`: funciones sobre matrices (rotación ortogonal por
  gradiente proyectado, target parcial, bi-cuartimín, Schmid-Leiman, SLiD,
  índices bifactor, transformación de un segundo orden) y la sintaxis del
  bifactor y del segundo orden para lavaan.
- `R/invariance.R`: invarianza entre grupos o longitudinal con
  `semTools::measEq.syntax()` (pasos, comparación, invarianza parcial, pruebas
  de puntuación, medias latentes, dMACS).
- Los factores se nombran en lavaan con alias: `F1, F2...` (primer orden o
  específicos), `G1...` (generales del bifactor) y `H1...` (segundo orden); con
  invarianza longitudinal, sufijo `_o<t>` por ocasión. `lat_alias` y
  `lat_names` en `run_factor()` los traducen.

## Modelos de ecuaciones estructurales (SEM)

- `R/sem_model.R`: especificación a partir de las opciones (`sem_spec()`:
  latentes, observadas, papeles y efectos), normalización de los efectos
  según los papeles (`normalize_paths()`), ciclos, caminos indirectos (también
  en serie), alias sintácticos y sintaxis de lavaan (`sem_syntax()`: efectos
  con etiquetas `p<k>` o, si están igualados, `e_<letra>`; indirectos `ind`,
  indirecto total `tind` y total `tot` con `:=`).
- **Identificación sin datos** (`sem_identification()`): rango de la matriz de
  derivadas numéricas de vech(Σ(θ)) respecto de los parámetros libres (tabla
  de lavaanify con `fixed.x = FALSE` y `auto.cov.y = FALSE`; Σ = F(I − A)⁻¹S(I − A)⁻ᵀFᵀ)
  en dos puntos aleatorios. Los parámetros no identificados son los que pesan
  en el espacio nulo.
- **Estimar con botón**: `opt_estimate()` guarda la clave de la especificación
  (`sem_key()`, hash de las opciones del modelo y de la estimación, no de la
  salida). El servidor la fija con `sem_estimate`; `run_sem()` solo estima si
  coincide con la de las opciones sin traducir (`ctx$raw_options`). Si no, da
  el diagrama, la identificación y una nota.
- `opt_paths()`: control propio (comet.js, `.cm-paths`) con tipo, orígenes,
  destinos, lista con buscador e «Igualar». El servidor le avisa con
  `paths-update` cuando cambian los papeles o se añade un efecto desde el
  diagrama (`sem_edit`).
- `R/sem_diagram.R`: diagrama con ggplot2 en centímetros (columnas por papel
  y profundidad de mediación; ítems a la izquierda de las exógenas, a la
  derecha de las endógenas y encima de las mediadoras; columnas de mediadoras
  elevadas si un efecto directo las salta). Las posiciones de las variables,
  en fracciones de la imagen, van en `it$sem` del resultado; el visor pone
  encima una capa (`.cm-sem-layer`) para arrastrar de una variable a otra.
- Estimación con `lavaan::sem(auto.cov.y = FALSE)`, en caché; *bootstrap* de
  todo el modelo si hay efectos indirectos. ω como en el AF (varianza
  implicada de los indicadores y varianza total de la latente).
- Pruebas: `tests/testthat/test-sem.R` (PoliticalDemocracy contra lavaan,
  rutas con igualdades y *bootstrap*, identificación, ciclos, diagrama).

### Segunda parte (interacciones, multigrupo, importación, sintaxis)

- **Interacciones:** efecto `reg` con `from` de dos variables. `sem_products()` crea `I<k>` (observadas, columna producto centrada) o la latente `FI<k>` con indicadores `q<k>_<j>` (doble centrado; emparejados o todos con todos). Solo se correlacionan los errores de los productos que comparten un indicador **de una latente** (una observada no tiene error; hacerlo dejaría el modelo sin identificar). `sem_syntax()` define los efectos condicionados (`cs<k>lo/mid/hi`), indirectos condicionados (`ci<n>…`) y el índice de mediación moderada (`imm<n>`).
- **Multigrupo:** opción `group`; las etiquetas llevan `_g<g>` salvo los efectos con `geq`. Invarianza con `fa_invariance_output()` sobre la sintaxis de medida; el modelo final usa `group.equal` según `inv_level`. Comparación: Wald por efecto (Holm) y LRT conjunto.
- **Importar de AF:** `sem_import_measurement()`; el servidor asigna los campos uno a uno (no `modifyList`, que borra las listas sin nombres).
- **Sintaxis:** `syntax` no vacía sustituye al constructor (`sem_from_syntax()`, `spec$user_syntax`). «Pasar a sintaxis» (`sem_builder_syntax()`) no se permite con interacciones latentes.
- **Diagrama:** los desplazamientos manuales se guardan en `.sem_pos` (cm); herramientas Conectar/Mover/Recolocar en `comet.js`.

### Variables categóricas en SEM (0.1.3)

- `sem_categorical()` (con los datos) decide qué observadas son categóricas: las nominales y, con `ord_categorical`, las ordinales. `sem_expand_categorical()` cambia cada una por sus ficticias («variable = categoría») en la especificación: cada efecto, covarianza o interacción se repite por ficticia y guarda `orig` (el efecto original) y, si la categórica modera, `cat_var`/`cat_m`. El resto (alias, sintaxis, identificación, estimación, multigrupo) trabaja con la especificación expandida; el diagrama usa la original (`spec_d`) y `sem_back(al, spec$dummy_of)` junta los coeficientes de las ficticias («a / b»).
- `sem_estimate()` crea las ficticias (0/1) a partir de los datos; no se centran. Su media (`cat_mean`) se usa en los efectos condicionados cuando el producto es latente (doble centrado).
- `sem_syntax()` define `cc<id>_<j>` (efecto de la focal en la categoría j), `cci<n>_<j>` (indirecto en la categoría j) y `cdi<n>_<m>` (diferencia del indirecto con la referencia). `sem_cat_tests()`: Wald conjunto de las ficticias de cada efecto.
- Entre latentes producto distintas, los indicadores que comparten un indicador de una latente tienen los errores correlacionados (`x1·B` con `x1·C`).
- Las ordinales exógenas no van a `ordered` (lavaan no las admite) ni hacen pasar a ULSMV.

## Sección Variables (0.1.4; 0.1.5)

`build_option_tag()` pone, en la sección de tipo `variables` con cajas de variables, la lista (`variable_list_ui()`, siempre visible, solo nombres) y las cajas en `div.cm-opt-variables-boxes`: dos columnas, como en jamovi y JASP (`.has-varlist` en `comet.css`). Desde la 0.1.5 las dos columnas tienen el mismo ancho. La flecha de cada caja queda entre las columnas y las variables de las cajas múltiples se apilan. Con el contenido del panel por debajo de 330 px (consulta de contenedor `cm-opts`), una sola columna. El panel se abre a 460 px; su ancho se guarda con la clave `options-analysis-3`.

Panel replegado (0.1.5): el botón `.cm-fold` de la cabecera pone `.is-folded` en `#pane-options-analysis` (58 px; se oculta el divisor) y se guarda en `localStorage` (`comet-options-folded`). Cada cabecera de la pila lleva `.cm-stack-icon` con el icono de su menú (`menu_icon(a$menu)`), visible solo replegado, y `data-name` para el título al pasar el ratón. Pulsar un icono despliega el panel y abre ese análisis.

## Tamaño de los gráficos de los análisis

`result_plot()` numera los gráficos de cada ejecución (`options("comet.plot_ctx")`, que pone `run_analysis()`) y aplica el tamaño guardado en la opción interna `.plot_sizes` (lista por índice, con el título para no aplicarlo a otro gráfico si cambia la salida). Las opciones que empiezan por punto las conserva `resolve_options()` y no se muestran. El asa de la esquina envía `plot_resize` (índice, título, píxeles), y el servidor guarda pulgadas (px/96). `keep_aspect = TRUE` (diagrama de SEM) conserva la proporción.

## Manual

- **Fuentes** (`inst/manual/es/`): `indice.yaml` (capítulos, partes y los
  análisis que explica cada uno), un Markdown por capítulo
  (`analisis/<familia>.md` para los análisis) y `opciones/<familia>.yaml` con
  la descripción de cada opción (comunes y, en `overrides`, las que cambian
  en un análisis). Imágenes en `inst/manual/img/`, generadas con
  `dev-docs/manual/capturas.py`.
- **Directivas** (una línea propia): `<!-- comet:opciones id1 id2 -->` genera
  la tabla de opciones desde la definición de los análisis (secciones,
  etiquetas, alternativas y valores por defecto) con las descripciones del
  YAML; `<!-- comet:resultado {"analysis": ..., "options": {...}} -->` inserta
  el resultado real con los datos de ejemplo. Así, lo que depende del
  programa no se desfasa.
- **Al añadir un análisis** al manual: su capítulo en `indice.yaml` (con
  `analyses`) y la descripción de todas sus opciones; `test-manual.R`
  comprueba que no falta ninguna y que los valores citados en el texto
  coinciden con el resultado.
- **Una opción con ayuda** (`help`) no necesita descripción en el YAML: el
  manual usa la ayuda. Varios archivos pueden describir el mismo análisis (p.
  ej., `viz-comun.yaml` y los de cada menú de Visualización). En YAML, las
  claves `n` e `y` deben ir entre comillas (si no, se leen como lógicos).
- **Filtros de secciones** en la directiva de opciones: `+titulos-y-ejes`
  (solo esa sección) o `-estilo` (todas menos esa), con el nombre de la
  sección como en `manual_slug()`.
- **Enlaces entre capítulos:** `[texto](#cap-<id>)`. Los títulos de nivel 2
  con `{#id}` (p. ej., el id de un análisis) son anclas: el libro de la
  cabecera de un análisis abre su capítulo en ese punto.
- **Terminología:** los nombres de las partes de la interfaz están en el
  capítulo *La interfaz* y en el glosario; el programa y el manual deben
  usar siempre esos (por ejemplo, *preferencias* para las opciones generales
  y *opciones del análisis* para las de cada análisis).
- **En el programa** (`R/manual.R`, `manual_modal()`): ventana con el índice;
  se abre con el libro de la barra superior, desde Opciones o con el libro de
  cada análisis (su capítulo). **PDF**: `manual_standalone()` escribe un HTML
  autónomo y `dev-docs/manual/pdf.sh` lo imprime con Chrome.

## Estabilidad de la interfaz

Criterio: la interfaz no se mueve sola. Tras cualquier cambio, la posición de
desplazamiento, el foco y lo que está abierto quedan donde los dejó el usuario.

- Los paneles que dibuja el servidor (`renderUI`) dependen solo de lo que de
  verdad cambia: `ui_lang()` y `res_view()` (en `app_server.R`) solo avisan si
  cambia su valor, así que cambiar, p. ej., la letra no redibuja el panel de
  opciones ni el de resultados. Las Preferencias se dibujan de nuevo solo al
  cambiar el idioma o al leer los ajustes recordados.
- `comet.js` («Estabilidad de la interfaz») conserva el desplazamiento de los
  paneles que se vuelven a dibujar, lleva el visor al análisis nuevo
  (`cm-goto-result`) y, cuando cambian otros resultados, mantiene en su sitio
  el que se está viendo.
- Para que el análisis nuevo pueda quedar arriba, el visor añade al final solo
  el hueco necesario, y lo va quitando en cuanto deja de hacer falta (al
  desplazarse o al llegar más contenido): nunca queda espacio en blanco fijo.
- Zoom: se aplica con `zoom` en `<html>`, y `100vh` no se ajusta al zoom. Las
  alturas usan `var(--cm-vh)`, el alto de la ventana en unidades del zoom
  (comet.js lo actualiza al cambiar el zoom o el tamaño de la ventana).
- Desplegables de selectize: las opciones elegidas siguen en la lista
  (`hideSelected = FALSE`), marcadas; pulsarlas otra vez las quita. Un parche
  de `onOptionSelect` mantiene bajo el ratón la opción pulsada aunque el
  control crezca.
- Pruebas en el navegador (Playwright): preferencias, cajas de variables,
  factores y sus ítems, altura de la lista de variables, visor con análisis
  nuevos y recálculo de todo.

## Ventana del manual, barra de estado y «Acerca de COMET»

- La ventana del manual (`manual_window_ui()`) es flotante y no modal: se
  mueve por la barra, cambia de tamaño por los bordes, se maximiza con doble
  clic y recuerda su posición (`comet.manual.geom`).
- La barra de estado es común a las tres pestañas; a la derecha, la versión
  abre «Acerca de COMET» (`R/about.R`): versión y fecha (de DESCRIPTION),
  grupo, autoría, mención de Claude, licencia AGPL-3, cita (`comet_citation()`,
  también en `inst/CITATION` y en las referencias de los análisis), enlace para
  informar de un problema (issue de GitHub con versión, sistema operativo y R)
  y componentes de terceros. Lo mismo sale en el manual con la directiva
  `<!-- comet:acerca -->` y en la segunda página del PDF del manual.

## Guardar y Guardar como

- Con Edge o Chrome se usa el acceso a archivos del navegador (File System
  Access API, en comet.js «Proyectos»):
  - *Guardar como…* abre la ventana de Windows y escribe en el archivo elegido;
  - *Guardar* (Ctrl + S) sobrescribe el archivo del proyecto sin preguntar.
- *Abrir proyecto…* usa la ventana de abrir para que *Guardar* pueda escribir
  después en ese mismo archivo.
- Un proyecto abierto con doble clic (programa de escritorio) lo guarda R
  directamente en su archivo (`input$save_in_place`).
- Sin esa función del navegador, el proyecto se descarga.
- El nombre del proyecto va en el título de la ventana.
- La ventana de exportar también pregunta dónde guardar el documento.

## Exportar resultados

`R/export.R`. Ventana en Archivo → Exportar resultados: formato y análisis.

- Word: WordprocessingML escrito a mano (sin officer; solo `zip`). Tablas APA
  con número, título en cursiva, líneas horizontales y nota; anchos de columna
  según el contenido (las numéricas no se parten; si no cabe, letra de 9
  puntos); figuras con número, título y nota; informe APA y referencias; A4,
  número de página arriba a la derecha y cada análisis en una página nueva.
- PDF: la versión para imprimir de la página web (`print = TRUE`), impresa
  con Chrome o Edge sin ventana (`pdf_browser()`); con las letras de COMET.
- Página web: un archivo con `export.css` y `export.js` incluidos (botones de
  copiar). La cabecera `<head>` se escribe a mano: htmltools la pierde al
  convertir una página completa en texto (era la causa de que la exportación
  anterior perdiera los estilos).

## Programa instalado (Windows y macOS)

`installer/` y `.github/workflows/instalador-windows.yaml` e
`instalador-macos.yaml` (se ejecutan al empujar a la rama de la versión, con
etiquetas `v*` o a mano). Los instaladores llevan un R propio con todos los paquetes, sin lo que
COMET no usa (documentación, ayuda, pruebas, cabeceras y Tcl/Tk).

- **Programa** (`installer/app/main.js`, Electron, desde la 0.2.3; el mismo en
  Windows y macOS): ventana propia, sin depender de Edge, Chrome ni Safari.
  - Abre al instante la pantalla de carga (`splash.html` con `splash.gif`) y
    arranca con `launch.R` el R de `resources/R`. Siempre el mismo puerto
    (47620, si está libre): las preferencias se guardan por dirección.
  - Una sola instancia: si COMET ya está abierto, su ventana pasa al frente.
  - Al cerrar con cambios (`will-prevent-unload`), pregunta Guardar, No guardar
    o Cancelar; «Guardar» llama a `CometProject.saveAndTell()`.
  - Al cerrar la última ventana, espera a que R termine (hasta 8 s).
  - PDF: `export_print_pdf()` llama al propio programa (`COMET_APP`) con
    `--comet-pdf` y `--comet-html`.
  - De QUALIA a COMET y al revés: `comet:principal` y `comet:quali`.
- **Construcción:** `installer/app/construir.mjs` (con @electron/packager; aquí
  está la versión de Electron, que conviene actualizar en cada versión de COMET).
  Windows: `comet.iss`. macOS: `installer/macos/dmg.py` (dmgbuild).
- **Prueba:** `installer/app/probar.mjs` instala y usa el programa en las máquinas
  de GitHub, y deja capturas.
- **Sin firmar.** Windows y macOS avisan la primera vez.
- Proyectos `.comet`: los instaladores asocian la extensión, con su icono.
  - Con doble clic, el proyecto llega al arrancar (`COMET_PROJECT`).
  - Si COMET ya está abierto, el proyecto llega por `abrir.txt`, que la sesión
    lee cada segundo (`desktop_inbox_read()`). Si hay trabajo abierto, COMET
    pregunta antes de abrirlo.
- Logo e iconos vectoriales: `dev-docs/logo/trazar.py` traza el logo (último
  fotograma de la animación del logo) a SVG con potrace
  (`inst/app/www/comet-logo.svg` y la versión blanca). La «o» exacta, sobre un
  cuadrado blanco redondeado, da `comet.ico`, `favicon*.png` y el icono de los
  proyectos (`comet-proyecto.ico`).
- La pantalla de carga espera a que termine la animación (2,65 s; la GIF se
  reproduce una vez) antes de pasar a COMET.
- Si se cierra la pantalla de carga antes de que R responda, R se cierra solo
  (`run_desktop(timeout = 120)`).

## 7. Convenciones

- Los textos que ve el usuario siempre en los dos idiomas: lista
  `list(es = ..., en = ...)` o clave de `inst/i18n/*.yaml`.
- En el código R, los caracteres no ASCII dentro de cadenas se escriben con
  escapes (`"Mínimo"`); en los comentarios pueden usarse tildes. Así el
  paquete funciona en cualquier configuración regional y pasa `R CMD check`.
- Los marcadores de las traducciones (`{n}`, `{name}`...) no pueden llamarse
  `k`, `ke`, `l`, `la`... porque R los confundiría con los argumentos `key` y
  `lang` de `tr()`.

Caché: `cached(tag, key, expr)` (`R/cache.R`) guarda los cálculos costosos
con una huella (`rlang::hash`) de todo aquello de lo que dependen; cada método
con azar fija su semilla dentro de la expresión, para que el resultado no
dependa de lo que haya en la caché. En la aplicación, los cambios en las cajas
de variables esperan 1 s antes de calcular (`schedule_compute()`).

Análisis factorial: `R/analysis_factor.R` (lavaan, en Suggests mientras se
desarrolla) e índices en `R/factor_indices.R`. lavaan no está en el entorno de
Claude: las pruebas con lavaan se ejecutan en GitHub Actions, y el trabajo
"exploracion" imprime la salida de ejemplo (`dev-docs/ci/explorar.R`).

## Diagrama interactivo de SEM (0.1.6)

`sem_diagram()` pasa al navegador, además de las variables (`nodes`), los indicadores (`items`, con nombre `"<latente>::<ítem>"`) y los efectos de una sola variable (`edges`, extremos en fracciones de la imagen). En `comet.js` (`initDiagram`): selección por clic, rectángulo y Ctrl; en «Conectar», `sem_edit` con `from` (vector) y `to`, o con `x` (efecto moderado `x -> to`: el servidor añade `W -> to` y `x × W -> to`); en «Mover», `sem_move` con `moves` (lista de `name`, `dx`, `dy` en cm). Los desplazamientos de los indicadores se guardan en `.sem_pos` con su clave y se aplican después de colocarlos junto a su latente.

Números automáticos: `opt_number(..., auto = function(values, dataset))` muestra en la caja vacía el valor que se usará (p. ej., las réplicas del análisis paralelo) y se actualiza con el mensaje `cm-placeholder`.

## Manual en dos idiomas y tema oscuro (0.1.7)

- `inst/manual/es` e `inst/manual/en` tienen los mismos archivos, ids de capítulo y directivas (`<!-- comet:opciones … -->`, `<!-- comet:resultado … -->`); el programa muestra el del idioma del programa (`ui_lang()`). Las directivas nombran las secciones por su nombre en español (`+titulos-y-ejes`, `-estilo`) en los dos idiomas. Al cambiar un capítulo, hay que cambiarlo en los dos; `test-manual.R` comprueba que coinciden capítulos, directivas y descripciones de opciones.
- Las capturas en inglés están en `inst/manual/img/en/` (el manual inglés las cita como `img/en/…`). `dev-docs/manual/capturas.py inst/manual/img/en en` las rehace con el programa en inglés.
- Tema: ajuste `ui_theme` ("light"/"dark"). `comet.js` (`applyTheme`) pone `data-bs-theme` en `<html>`; `comet.css` define las variables oscuras en `html[data-bs-theme="dark"]`. Los colores de la interfaz deben usar las variables (`--cm-white`, `--cm-surface-2`, `--cm-line`, `--cm-muted`, `--cm-icon`…), no colores fijos.
- SEM: botón **Estimar** en la barra del diagrama (`.cm-sem-estimate`, misma clase `.cm-estimate`). Ctrl + Intro estima el análisis donde está el foco (opciones o resultado) o, si no, el abierto en el panel de opciones.

## Versión 0.1.8

- **Formatos de publicación** (`R/pub_style.R`): ajuste `pub_style` ("apa", "ama", "chicago"). `with_style(settings)` fija `comet.style` (y `comet.decimal`) en `run_analysis()`, `render_results()` y las exportaciones; `pub_style()` lo lee. `format_number(leading_zero = FALSE)` solo quita el cero en APA (y en AMA con `p = TRUE`, desde `format_p()`); `style_text()` cambia `*p*` por `*P*` en AMA (lo aplican `markup()` y `docx_runs()`); `note_label()`/`docx_note_label()` y `docx_caption()` dan las notas y los títulos de cada formato. Las referencias de `ref_db()` están en APA: `ref_parse()` las descompone (artículo, libro, capítulo) y `ref_format()` las escribe en AMA o Chicago; `package_reference_style()` usa la entrada de `citation()`. Una referencia nueva en `ref_db()` debe seguir el patrón APA de las demás (`test-references.R` comprueba que todas se descomponen).
- **Paquetes de R de cada análisis:** `credits_item()` (tipo "credits"), siempre al final de los resultados, con `package_role()` (qué aporta cada paquete). Un análisis puede añadir paquetes que dependen de los datos con `res$pkgs` (p. ej., MASS en la regresión logística ordinal). El informe APA conserva las referencias de los procedimientos y la cita de COMET.
- **SEM:** `paths` admite el tipo `"nocov"` (covarianza entre exógenas quitada; las demás están por defecto) y `"cov"` entre dos exógenas o entre residuos de mediadoras o endógenas (nunca exógena con endógena). Las igualdades de todos los parámetros están en la opción `equalities` (tipo `"eqs"`, lista de `list(key, eq)`; claves en `sem_param_key()`/`sem_param_list()`; etiquetas `q_<letra>` en la sintaxis, `e_<letra>` en los efectos). En el diagrama: `sem_cov` (Correlacionar), `sem_delete` (Supr, con las claves de `picks`), `sem_history` (Deshacer y Rehacer; historial de la sesión en `st$sem_hist`), y `sem_edit` quita, invierte o añade. `sem_apply()` lleva los cambios al panel de opciones (`paths-update`, `eqs-update` y la caja de correlaciones entre errores). Si se quita alguna covarianza entre exógenas observadas, `sem_syntax()` devuelve `free_x` y se estima con `fixed.x = FALSE`.
- **AFEC con división de la muestra** (`R/ecfa.R`): `ecfa_split_run()` (réplicas), `ecfa_align()` (permutación y signo por congruencia de Tucker) y `ecfa_split_plot()`.
- Menú **Próximamente** en la cinta (módulos previstos agrupados), espera de 1 s tras elegir variables y frase en la pantalla de carga.

## Versión 0.1.9

- **Grupos de ítems** (`opt_subscales`, comet.js «Subescalas»): fichas «sin asignar» con selección múltiple, zona de crear un grupo, mover o copiar (Ctrl) entre grupos, Supr, «Agrupar por nombre» y letras en la lista de variables (solo el control `factors` o `subscales`). varlist.js entrega a `window.CometSubscales` lo que se suelta sobre un grupo. El valor guardado no cambia.
- **Números fuera de límites:** el servidor los corrige con `resolve_options()` y ahora devuelve a la caja el valor usado, con un aviso.
- **SEM:** efectos directos quitados en una moderación (X → Y o W → Y), discontinuos con punta abierta.
- **Software utilizado:** `credits_item()` empieza por COMET; el informe APA solo lleva las referencias de los procedimientos.
- **Inglés:** ortografía estadounidense en la interfaz, los resultados y el manual; notación de los diseños en inglés CR y RM (en español, CA y MR).
- **Barrido** (`dev-docs/ci/barrido.R`): cada análisis y gráfico con las opciones por defecto, todas las casillas y cada valor de cada elección, en tres combinaciones de idioma, separador y formato, con dibujo y exportación a Word y HTML.
- **Instalador de macOS** (`.github/workflows/instalador-macos.yaml`, `installer/macos/`): R oficial de CRAN reubicado dentro de `COMET.app` (`reubicar.py`: rutas, rpath, bibliotecas universales y enlaces), `.pkg` para Aplicaciones (`.dmg` desde la 0.2.3); macOS 14 o posterior.

## Versión 0.1.10

- **SEM, papeles:** dos cajas (exógenas y endógenas); la opción `mediators` ya no existe y `resolve_options()` pasa sus variables a `endogenous` (proyectos anteriores). `sem_roles(options, paths)` da los papeles efectivos según los efectos: una exógena que recibe un efecto es endógena; `med` son las endógenas que además producen efectos (solo para colocar y describir). `sem_path_allowed()` admite efectos entre dos variables cualesquiera; los efectos hacia nominales se bloquean en `sem_edit` (`sem_nominal()`) y dan error al estimar. `sem_role_changes()` y `sem_role_notice()` avisan del cambio de papel; `sem_keep_moved()` deja en su sitio las variables movidas a mano que cambian de columna.
- **SEM, moderaciones:** el efecto principal quitado no se dibuja (se queda su zona invisible para volver a soltar).
- **SEM, barra del diagrama:** encima del diagrama, en un hueco propio (no tapa las variables).
- **AFEC:** réplicas desde 1 (sin mínimo de 100).

## Revisión de la 0.1.10 (rama `revision-0110`)

- **Sintaxis de lavaan segura** (`R/lavaan_safe.R`): `check_lavaan_syntax()` antes de cualquier llamada a lavaan o semTools con sintaxis (modificadores con números, textos, etiquetas y las funciones de los modificadores; `:=` y restricciones solo con funciones matemáticas). `lav_call(fn, args)` llama a lavaan por su nombre (lavaan < 0.6-18 falla con `do.call(lavaan::cfa, …)`).
- **Proyectos:** `read_project()` rechaza archivos con funciones, entornos o expresiones (`project_plain_data()`), comprueba la estructura de los datos (`valid_project_dataset()`) y solo acepta gráficos incrustados (`valid_project_result()`). Se guardan con xz de nivel 1.
- **Multigrupo:** `group.label` con el orden de las categorías (SEM e invarianza).
- **Rendimiento:** `variable_for_analysis()` convierte los valores distintos; `mardia_test()` sin la matriz n × n; tau-b de Kendall en O(n log n) (`src/kendall.c`, `kendall_test()`); `shiny.maxRequestSize` de 2 GB en `comet_app()`.
- Pruebas: `tests/testthat/test-revision-0110.R`.

## Versión 0.1.11

- **SEM:** IC de Monte Carlo de los parámetros definidos sin *bootstrap* (`sem_mc_ci()`, opciones `indirect_ci` y `n_mc`; la semilla se comparte con el *bootstrap*); `single_rel` fija la varianza de error de los indicadores únicos.
- **Dimensionalidad:** `pa_crit = "auto"` (media con policóricas, percentil 95 con Pearson).
- **Pruebas *t* relacionadas:** *d*~av~ por defecto.
- **ANOVA:** con factores intra, η²~G~ siempre y en el informe APA.
- **Correlación:** sin corrección por defecto; la columna dice la corrección («*p* (BH)»).
- **Regresión logística:** `firth` (binaria): `firth_fit()` y perfil penalizado.
- **χ² de independencia:** `risk_event` y `risk_group` (categoría y grupo del riesgo); `v_corr` (Bergsma, 2013).
- **Supuestos:** la nota común de `assumption_table()` dice que son orientativos.
- **Análisis factorial:** la tabla de varianza explicada da siempre el % acumulado; con factores correlacionados, la suma de cada factor es diag(ΦΛ′Λ), como psych y jamovi (prueba en `test-factor.R`).
- **Desplegables de selección (`comet.js`, `patchSelectize`):** mientras la lista está abierta, `positionDropdown` conserva su posición inicial (no sigue a la caja cuando crece) y no se le añade relleno; la caja tiene el mismo relleno con elementos o sin ellos (prueba en `test-estetica.R`).
- Pruebas: `tests/testthat/test-v0111.R`.
- **SEM, se estima lo que se dibuja:** `auto.cov.lv.x = FALSE` (en la estimación y en `sem_identification()`); `sem_syntax()` escribe las covarianzas entre latentes exógenas y, si hay una latente con una observada exógena (o una observada exógena que no predice nada), todas las de las exógenas con `fixed.x = FALSE`, porque con `fixed.x` lavaan deja en 0 la covarianza latente–observada. Los términos producto covarían con las exógenas y entre sí. Modelos sin endógenas (solo covarianzas) se estiman: la tabla de *R*² se omite sin endógenas. Las latentes nunca se cuentan como «sin efectos»; las exógenas observadas entran por sus covarianzas.
- **Diagrama:** sin endógenas, los arcos de las covarianzas van por la derecha (no pisan los indicadores).

## Versión 0.1.12

- **SEM, arcos ajustables:** en el modo Mover, cada arco (covarianza o correlación entre errores) muestra un punto en su centro (`.cm-sem-bend`); arrastrarlo envía `sem_bend` con la proporción de la nueva profundidad, y el servidor guarda el factor en `.sem_pos[["~<clave>"]]` (0,1 a 4,5). `sem_diagram()` multiplica la curvatura de partida por ese factor (`bend()`; |curvatura| ≤ 1,6, sin cambiar de lado). Recolocar los borra con las posiciones; Deshacer y Rehacer los incluyen.

## Versión 0.1.13

- Sin cambios en el programa. Una prueba de SEM («se estima lo que se dibuja»)
  comparaba también la clase que lavaan 0.7 deja en `fitMeasures()`; ahora
  compara solo los valores.

## Versión 0.1.14

- **Actualizar:** los `.js` y `.css` propios se enlazan con `app_asset()`, que
  añade una marca de su contenido. Sin ella, tras actualizar, el navegador
  podía usar los archivos guardados de la versión anterior.
- **«Próximamente»:** los módulos previstos enteros van juntos en un
  desplegable en gris, con su separador, en el orden de `menu_groups()`. Se
  añaden Modelos mixtos, Modelos de estado-espacio y Meta-análisis.
- El diagrama de SEM deja de usar `label.size`, obsoleto en ggplot2 3.5.

## Versión 0.2.1

- **QUALIA integrado, como módulo.** Sale del catálogo de análisis:
  `list_modules()`, con su botón (`data-module`) al final de la cinta y su
  entrada en el buscador.
- **Cinta de Análisis:** análisis y «Próximamente», asistente y, tras dos rayas,
  los módulos. Los botones con desplegable se estiran como los demás: todos los
  iconos y nombres quedan alineados.
- **Botón QUALIA:** borde permanente; en amarillo si `quali_is_empty()` es falso.
- **Abrir un proyecto con QUALIA** abre las dos ventanas (mensaje `cq-open`). En
  el programa instalado lo permite `--disable-popup-blocking`, en los dos
  lanzadores y en `desktop_open()`: esa ventana es solo de COMET. En un
  navegador puede bloquearse, y entonces se abre solo COMET.
- La ventana de QUALIA se titula «QUALIA», sin «COMET»: los lanzadores buscan la
  de COMET por su título.
- **Manual:** capítulo básico en `modulos/quali.md`; el completo, en `quali/`.
- **Barra superior, igual en las dos ventanas** (`header_actions_ui()`): ir a la
  otra ventana, Deshacer, Rehacer, Guardar, manual y preferencias. El botón de
  ir a QUALIA solo se ve si está abierta (`hub$windows`). En un Mac, `comet.js`
  cambia los atajos de los textos por los suyos (⌘Z, ⇧⌘Z, ⌘S).
- **Deshacer y Rehacer en COMET:** un solo historial con el estado de los datos y
  de los análisis (`hist_note()`, `hist_restore()` en `app_server.R`). Una acción
  nueva que cambie el estado se anota sola en medio segundo; si no debe juntarse
  con la anterior, llama antes a `hist_note()`. Lo que cambia por sí mismo
  (guardar variables con los resultados) usa `hist_absorb()`. Los botones del
  diagrama de SEM usan este mismo historial.
- **Preferencias** en las dos ventanas: `settings_server()`
  (`R/app_settings.R`). QUALIA las envía a COMET (`hub$settings_in`).

## Versión 0.2.2

- **Inicio de QUALIA** con las clases y los iconos del de COMET (`welcome()` en
  `quali.js`) y el logotipo conjunto.
- **Icono de QUALIA:** lo crea `dev-docs/icono-quali.py` (SVG, PNG y
  `installer/quali.ico`). En Windows, `comet-ventana.exe` se lo pone a su
  ventana, con su propio identificador en la barra de tareas.
- **Matriz:** el número de segmentos de cada celda los muestra u oculta en ella.
- **Acerca de COMET:** creador y mantenedor, coautores y contribuidores salen de
  los papeles de `Authors@R` en DESCRIPTION (`cre`; `aut` sin `cre`; `ctb`). Sin
  nadie, una raya. La cita sigue sin autores (`comet_show_authors`).

## Modelos mixtos (0.2.9)

Especificación: `claude/especificacion-mixtos.md`, en el proyecto de COMET.

| Archivo | Qué hace |
|---|---|
| `R/analysis_mixed.R` | Opciones, preparación de los datos y tablas principales. |
| `R/mixed_design.R` | Estructura: qué agrupación está dentro de cuál, nivel de cada VI, términos, centrado, matriz de diseño y ecuaciones. |
| `R/mixed_engine.R` | Estimación con lme4/lmerTest, pruebas, *R*², CCI, bootstrap. |
| `R/mixed_glmmtmb.R` | Lo que se estima con glmmTMB (binomial negativa, exceso de ceros, gamma, beta y beta ordenada). Aislado por la licencia de TMB (solo GPL-2). |
| `R/mixed_output.R` | Tablas opcionales, gráficos y variables guardadas. |
| `R/mixed_cards.R` | Tarjetas del panel (las dibuja el servidor; `comet.js` envía los cambios). |

- **Valor de `design`:** solo lo que cambia respecto a lo detectado o a lo que hay por defecto: registros `list(k, a, b, v)`, descritos al principio de `R/mixed_design.R`. Desde R, lo mismo: `design = list(list(k = "slope", a = "centro", b = "basal", v = TRUE))`.
- **Matriz de diseño propia:** todos los modelos se estiman con columnas numéricas. Las pruebas de tipo III, las medias marginales y las comparaciones son combinaciones lineales (filas `L`) de los coeficientes; no se usa emmeans.
- **Tipo III:** los coeficientes con codificación de desviación se expresan en los del modelo estimado (`mixed_type3()`), sin volver a estimarlo.
- **Sin correlaciones y con factores:** la pendiente del factor es un bloque aparte, con codificación de desviación.
- **Ajustes singulares:** el *R*² se calcula con la varianza estimada (aunque sea 0). Con glmmTMB, si la hessiana no es invertible, los errores típicos se calculan con las varianzas fijadas en su estimación.
- **Diferencia con jamovi (GAMLj 3.6.3):** con pendientes no correlacionadas, su *R*² no cuenta la varianza de las pendientes; COMET sí, como en el modelo correlacionado.
- **AIC con REML y factores:** depende de la codificación de los factores, así que puede no coincidir entre programas. El de ML no depende.
- `pbkrtest` está en Suggests porque una de sus dependencias pide R 4.5; los instaladores lo incluyen (`installer/packages.R`).
- Referencia de jamovi y JASP: `tests/testthat/test-mixed.R`, con los datos en la ruta `COMET_ML3` (no se publican).
- Capturas: `dev-docs/manual/capturas_mixtos.py`.

## Módulo QUALIA (análisis cualitativo, ventana propia)

- **Ventanas:** el botón de la cinta abre `?cuali=<clave>`, otra sesión de
  Shiny. Las dos comparten `quali_hub()` (`R/app_quali.R`): proyecto,
  historial y avisos.
- **Modelo** (`R/quali_model.R`): estructura del proyecto al principio del
  archivo. Todo cambio pasa por `quali_apply(q, op)`, función pura; añadir una
  operación es añadir un caso y su prueba. Las posiciones de los segmentos
  son en caracteres, desde 0; `quali.js` las convierte si hay emojis.
- **Textos** (`R/quali_text.R`): corregir un documento codificado recoloca los
  segmentos (`quali_retext()`, diferencias por palabras con el algoritmo de
  Myers); buscar en todos los documentos; importar un libro de códigos; traer
  atributos de la base abierta.
- **Casos:** `quali_case_of()` (participante o, si no hay, documento). Los usan
  la matriz de resúmenes (`summaries`) y la tabla de participantes; en
  `quali.js`, `caseOf()`.
- **Documentos codificados** (`R/quali_docs.R`): Word (con `docx_package()`,
  comentarios al margen incluidos), PDF y página web.
- **Archivos:** todas las descargas pasan por `saveFile()` en `quali.js`: pide
  dónde guardar, avisa al servidor de lo que se quiere (`cq_prepare`) y recoge
  el contenido de `cq_file`. El proyecto lo guarda siempre la ventana principal
  (`CometProject.saveFrom()` en `comet.js`); la primera vez, el acceso al
  archivo elegido en QUALIA se le envía con `postMessage`.
- **Manual propio:** `inst/manual/<idioma>/quali/`, con su índice
  (`manual_index(lang, "quali")`). Misma ventana flotante que el de COMET.
- **Nombre:** el módulo se llama QUALIA en los dos idiomas. El logotipo
  (`quali-logo-white.svg`) es Major Mono Display (OFL) pasada a trazos.
- **Importar** (`R/quali_import.R`), **resultados** (`R/quali_analysis.R`,
  objetos `results()` con dos elementos propios, `quali_segments` y
  `quali_kwic`; `quali_plain_items()` los pasa a tablas para exportar) y
  **base de datos** (`R/quali_export.R`).
- **Mapa** (`R/quali_map.R`): posiciones en `map` y relaciones en `code_links`.
  Las medidas de las cajas y las curvas están repetidas en `quali.js`
  (`mapBox`, `mapCurve`, `mapBows`, `mapSupport`): cambiar las dos.
- **Documentos incluidos:** `quali_select_docs()`, con la misma regla en
  `quali.js` (`docMatches`, `docIncluded`).
- **Seudonimizar** (`R/quali_pseudo.R`): la tabla de equivalencias solo está
  en la sesión de la ventana, nunca en el proyecto ni en la copia.
- **Opciones de Análisis:** el servidor las envía solo al abrir un proyecto
  (`hub$opened`), no tras cada cambio: pisaría lo que se acaba de marcar.
- **Archivos de la interfaz:** los `.js` y `.css` propios se enlazan con
  `app_asset()`, que añade una marca de su contenido; si no, tras actualizar, el
  navegador puede usar los de la versión anterior (QUALIA salía en blanco).
- **Navegador:** `www/quali.js` y `www/quali.css`. Los textos están en
  `quali.js` dentro de `inst/i18n/*.yaml`.
- **Archivo `.comet`:** elemento `quali`; `quali_validate()` lo comprueba al
  abrir. Las versiones sin el módulo lo ignoran (y lo pierden si guardan).
- **Copia de seguridad:** `quali_recovery_*()`, solo con la opción
  `comet.recovery` (`run_app()` y `run_desktop()`), nunca en un servidor.
- **Previsto:** varios codificadores y acuerdo, REFI-QDA (`.qdpx`), curva de
  saturación, varios participantes por documento (grupos focales).

**Coherencia entre análisis (0.2.6).** Niveles de confianza en porcentaje (`ci_level`, 95) y escritos con `level_text()`; nota de los asteriscos con `stars_note()`; valores escritos a mano en notas y criterios, con punto y dentro de `dec_text()` (respeta la coma decimal de los ajustes); símbolos estadísticos en cursiva (*gl*, *DT*, *ET*, *t*…); tablas de coeficientes en el orden *B*, *ET*, IC, estadístico, *gl*, *p*, tamaño o coeficiente estandarizado.

**Valores por defecto y ceros iniciales (0.2.7).** Tamaños del efecto por defecto: los menos sesgados y más comparables (*g* de Hedges, ω²~p~, también en MANOVA, y η²~G~ con factores intra); todas las comprobaciones de supuestos, activadas. El cero inicial depende del formato (`format_number()`): APA y Chicago lo quitan en lo que no puede pasar de 1 (y, por costumbre, en β y las cargas); AMA, solo en las probabilidades (`p = TRUE`). En las tablas, `"number_nolead"` o, si solo afecta a algunas filas o a un intervalo, `res_col(..., nolead = )`. Lo que puede pasar de 1 (*B*, *d*, *w*, dMACS) lleva `"number"`.

**Cita de COMET.** Los autores salen de `DESCRIPTION` (papel «aut»), también en `inst/CITATION`: para añadir coautores basta con ponerlos ahí (y en README.md).

**Capturas del manual de QUALIA.** `dev-docs/manual/capturas_quali.py inst/manual/img es` e `inst/manual/img/en en`, con el programa en marcha y sin proyecto abierto; usa el proyecto de ejemplo.
