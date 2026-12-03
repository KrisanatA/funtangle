#' Interactive function call graph of an R package
#'
#' Draws how the functions of a package call one another. Click a function to
#' see its documentation, arguments, lines of code, callers, callees and
#' source. The packages it depends on are drawn in grey boxes holding just the
#' functions that are used from them.
#'
#' The widget has a search box for switching package.
#'
#' * **Static pages** (Quarto, R Markdown, saved HTML): every package in `x`
#'   is analysed now and embedded in the page, and the search box switches
#'   between them.
#' * **Shiny**: also pass `choices` (for example [cran_packages()]). Picking a
#'   package that is not embedded asks the server for it; call
#'   [funtangle_observe()] in the server function to answer those requests.
#'
#' Big packages open as a map: one box per file (or cluster), with the
#' calls between two boxes merged into one arrow whose width grows with the
#' number of calls. Helpers called from all over the package ("hubs", such
#' as a `stop()` wrapper) and dependency boxes keep their arrows hidden until
#' a function using them is selected, so they do not tie every box to every
#' other. Double-click a box to open it, or a function to see its
#' neighbourhood; Back (or Backspace) undoes either.
#'
#' @param x Package name(s) to embed, as a character vector, or one or more
#'   [funtangle_graph()] (or [funtangle_files()]) results: a single one, or a
#'   list of them. Graphs can be filtered or mutated with tidygraph first. The
#'   first is shown when the widget loads.
#' @param choices Extra package names to offer in the search box. In Shiny
#'   these are fetched on demand; on a static page they are listed but cannot
#'   be loaded, so leave this `NULL` there.
#' @param layout Initial graph layout. `"auto"` (default) uses the layered
#'   `"dagre"` for packages shown function by function (up to 250 of them)
#'   and for neighbourhoods, and `"fcose"` for maps of groups and bigger
#'   graphs. `"dagre"` is
#'   layered (callers to the left of callees), `"fcose"` and `"cose"` are
#'   force directed (`"fcose"` is much faster), and there are also
#'   `"breadthfirst"`, `"concentric"` and `"grid"`. It can be changed in the
#'   widget.
#' @param group How to group functions into boxes, which open with a
#'   double-click. `"file"` makes one box per source file; `"cluster"` one
#'   per community of functions that call one another (found with the Louvain
#'   method), which also works for installed packages that have no files;
#'   `"none"` shows every function. `"auto"` (default) shows every function
#'   in packages of up to 80 functions and groups bigger ones by file (by
#'   cluster when there are no source files). It can be changed in the widget.
#' @param show_deps Draw the grey dependency boxes initially.
#' @param scroll_zoom Zoom the graph with the plain mouse wheel. Off by default
#'   so that scrolling a document moves past the widget; zoom with Ctrl/Cmd +
#'   wheel, a trackpad pinch or the zoom buttons instead. Turn it on when the
#'   widget fills the whole page, as in [funtangle_app()].
#' @param colour_by How to colour functions initially: by `"type"` (exported
#'   or internal; the default), cyclomatic `"complexity"`, `"tests"` (whether
#'   the tests use them), `"unused"`, or `"coverage"` (needs `coverage` passed
#'   to [funtangle_graph()]). It can be changed in the widget.
#' @param focus Name of a function (or, with `view = "files"`, a file) of the
#'   first package to select when the widget loads, opening its details.
#' @param view Show `"functions"` (the default) or `"files"`: one box per R
#'   script, with the calls between files. It can be changed in the widget.
#'   A [funtangle_files()] graph always opens on the file view.
#' @param ... Passed to [funtangle_graph()] when `x` holds package names, e.g.
#'   `include_base = TRUE` or `source = "cran"`.
#' @param width,height Widget size; any CSS unit.
#' @param elementId Optional element id.
#'
#' @return An htmlwidget.
#' @export
#' @examples
#' \dontrun{
#' funtangle("tools")
#' funtangle(c("glue", "tools"), layout = "cose")
#' }
#' # the example package, coloured by complexity, opened on one function
#' shapes <- funtangle_graph("shapes", path = funtangle_example())
#' funtangle(shapes, colour_by = "complexity", focus = "classify")
funtangle <- function(x,
                      choices = NULL,
                      layout = c("auto", "dagre", "fcose", "cose", "breadthfirst", "concentric", "grid"),
                      group = c("auto", "file", "cluster", "none"),
                      show_deps = TRUE,
                      scroll_zoom = FALSE,
                      colour_by = c("type", "complexity", "tests", "unused", "coverage"),
                      focus = NULL,
                      view = c("functions", "files"),
                      ...,
                      width = "100%",
                      height = "650px",
                      elementId = NULL) {
  layout <- match.arg(layout)
  group <- match.arg(group)
  colour_by <- match.arg(colour_by)
  view <- match.arg(view)
  data <- lapply(as_graph_list(x, ...), graph_to_widget)
  embedded <- vapply(data, function(d) d$package$name, "")
  names(data) <- embedded

  widget_x <- list(
    packages = data,
    choices = sort(unique(c(embedded, choices %||% character()))),
    selected = if (length(embedded)) embedded[[1]] else NULL,
    options = list(
      layout = layout,
      group = group,
      show_deps = isTRUE(show_deps),
      scroll_zoom = isTRUE(scroll_zoom),
      colour_by = colour_by,
      focus = focus,
      view = view
    )
  )

  htmlwidgets::createWidget(
    name = "funtangle",
    x = widget_x,
    width = width,
    height = height,
    package = "funtangle",
    elementId = elementId,
    sizingPolicy = htmlwidgets::sizingPolicy(
      defaultWidth = "100%",
      defaultHeight = 650,
      browser.fill = TRUE,
      knitr.figure = FALSE,
      knitr.defaultWidth = "100%",
      knitr.defaultHeight = 650
    )
  )
}

as_graph_list <- function(x, ...) {
  if (missing(x) || is.null(x)) {
    return(list())
  }
  if (is.character(x)) {
    return(lapply(unique(x), funtangle_graph, ...))
  }
  if (inherits(x, "funtangle_graph")) {
    return(list(x))
  }
  if (is.list(x) && !inherits(x, "igraph") && length(x) &&
    all(vapply(x, inherits, NA, "funtangle_graph"))) {
    return(unname(x))
  }
  stop("`x` must be package names or funtangle_graph() results.", call. = FALSE)
}

#' Shiny bindings for funtangle
#'
#' Output and render functions for using [funtangle()] in Shiny.
#'
#' The widget reports back to the server through these inputs, where `id` is
#' the `outputId`:
#'
#' * `input$<id>_package`: the package currently shown.
#' * `input$<id>_function`: the function last clicked, a list with `package`
#'   and `name` (and `external = TRUE` for a function from a dependency).
#' * `input$<id>_request`: a package the user picked that is not loaded yet;
#'   [funtangle_observe()] answers these.
#'
#' @param outputId Output variable to read from.
#' @param width,height Any valid CSS unit.
#' @param expr An expression that returns a [funtangle()] widget.
#' @param env The environment in which to evaluate `expr`.
#' @param quoted Is `expr` a quoted expression?
#' @name funtangle-shiny
#' @export
funtangleOutput <- function(outputId, width = "100%", height = "650px") {
  htmlwidgets::shinyWidgetOutput(outputId, "funtangle", width, height, package = "funtangle")
}

#' @rdname funtangle-shiny
#' @export
renderFuntangle <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  htmlwidgets::shinyRenderWidget(expr, funtangleOutput, env, quoted = TRUE)
}

#' Update a funtangle widget from a Shiny server
#'
#' `funtangle_proxy()` refers to a widget that is already on the page, and
#' `funtangle_update()` sends it a new package without re-drawing the whole
#' widget (packages already sent stay cached in the browser).
#' `funtangle_observe()` wires this up for you: it answers every package the
#' user picks in the widget's search box.
#'
#' @param outputId The id used in [funtangleOutput()].
#' @param session The Shiny session.
#' @param proxy A `funtangle_proxy` object.
#' @param x A package name or spec (such as `"r-lib/cli"` or `"glue@1.6.0"`;
#'   see [funtangle_graph()]), or a [funtangle_graph()] result.
#' @param ... Passed to [funtangle_graph()].
#' @return `funtangle_proxy()` returns a proxy object; `funtangle_update()`
#'   returns the proxy invisibly; `funtangle_observe()` returns the observer.
#' @export
#' @examples
#' \dontrun{
#' library(shiny)
#' ui <- fluidPage(funtangleOutput("web"))
#' server <- function(input, output, session) {
#'   output$web <- renderFuntangle(funtangle("glue", choices = cran_packages()))
#'   funtangle_observe("web")
#' }
#' shinyApp(ui, server)
#' }
funtangle_proxy <- function(outputId, session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) stop("funtangle_proxy() must be called from a Shiny server.", call. = FALSE)
  structure(list(id = session$ns(outputId), session = session), class = "funtangle_proxy")
}

#' @rdname funtangle_proxy
#' @export
funtangle_update <- function(proxy, x, ...) {
  stopifnot(inherits(proxy, "funtangle_proxy"))
  # `request` is what was asked for (maybe a spec such as "r-lib/cli" or
  # "glue@1.6.0"); the widget files the result under that name
  request <- if (inherits(x, "funtangle_graph")) igraph::graph_attr(x, "funtangle_package")$name else x
  send <- function(type, ...) {
    proxy$session$sendCustomMessage("funtangle-message", list(
      id = proxy$id, type = type, package = request, request = request, ...
    ))
  }
  data <- tryCatch(
    graph_to_widget(if (inherits(x, "funtangle_graph")) x else funtangle_graph(x, ...)),
    error = function(e) e
  )
  if (inherits(data, "error")) {
    send("error", message = conditionMessage(data))
  } else {
    send("data", data = data)
  }
  invisible(proxy)
}

#' @rdname funtangle_proxy
#' @export
funtangle_observe <- function(outputId, ..., session = shiny::getDefaultReactiveDomain()) {
  proxy <- funtangle_proxy(outputId, session)
  args <- list(...)
  shiny::observeEvent(session$input[[paste0(outputId, "_request")]], {
    req <- session$input[[paste0(outputId, "_request")]]
    do.call(funtangle_update, c(list(proxy, req$package), args))
  })
}

#' Explore any CRAN package in a Shiny app
#'
#' Launches a small app with a funtangle widget whose search box covers all of
#' CRAN. Packages are analysed from their source tarball (or the installed
#' copy), so nothing needs installing.
#'
#' @param package Package to show first.
#' @param choices Package names to search; defaults to all of CRAN.
#' @param ... Passed to [funtangle_graph()].
#' @return A Shiny app object; printing it runs the app.
#' @export
#' @examples
#' \dontrun{
#' funtangle_app("dplyr")
#' }
funtangle_app <- function(package = "funtangle", choices = cran_packages(), ...) {
  ui <- shiny::fillPage(
    padding = 8,
    title = "funtangle",
    funtangleOutput("web", height = "100%")
  )
  server <- function(input, output, session) {
    output$web <- renderFuntangle(
      funtangle(package, choices = choices, scroll_zoom = TRUE, ...)
    )
    funtangle_observe("web", ...)
  }
  shiny::shinyApp(ui, server)
}
