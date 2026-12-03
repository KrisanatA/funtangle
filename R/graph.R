# The tidy interface: a package as a tidygraph network.

#' @importFrom dplyr .data
NULL

#' A package's function calls as a tidygraph network
#'
#' Analyses a package (see [funtangle_data()] for what is found and where the
#' code can come from) and returns it as a [tidygraph::tbl_graph()]: one node
#' per function, one edge per caller-callee pair. Everything about a single
#' function is a node column; the number of call sites between two functions
#' is the edge `weight`. Anything that can be computed from the graph itself,
#' such as in- and out-degree, is left to tidygraph:
#' `mutate(calls_in = centrality_degree(mode = "in", weights = weight))`.
#'
#' @section Nodes:
#' One row per function. `name` is unique: `fun`, `Class$method` (R6),
#' `generic,Class` (S4 methods) or `pkg::fun` for a dependency's function.
#'
#' * `package`, `internal`: the package the function belongs to, and whether
#'   that is the analysed package (`FALSE` for dependency functions, whose
#'   other columns are `NA`).
#' * `kind`: `"function"`, `"s3_generic"`, `"s3_method"`, `"s4_generic"`,
#'   `"s4_method"` or `"r6_method"`.
#' * `exported`, `file`, `line`, `loc` (lines of code), `n_args`, `args`
#'   (the signature), `complexity` (cyclomatic).
#' * `unused` (nothing reaches it from the exported interface), `tested`
#'   (`"direct"`, `"indirect"` or `"none"`; `NA` without tests), `coverage`
#'   (percent, when covr results are given).
#' * `generic`, `class`, `dispatched_from`: S3/S4 method details;
#'   `r6_class`, `visibility`: R6 method details; `defined_by`, `created_by`:
#'   how the function was made (assignment, factory, `setMethod()`, ...).
#' * `topic`: the Rd topic documenting it; `code`: its source.
#'
#' @section Edges:
#' * `type`: `"call"` (to one of the package's own functions), `"dispatch"`
#'   (from a generic to one of its methods) or `"external"` (to a
#'   dependency's function).
#' * `weight`: the number of call sites (1 for dispatch).
#'
#' Calls a function makes to itself are kept as loops.
#'
#' @section Graph attributes:
#' Package-level information is kept with the graph, out of the node and
#' edge data: `igraph::graph_attr(g, "funtangle_package")` (name, version,
#' source, dependencies and totals) and `igraph::graph_attr(g,
#' "funtangle_docs")` (the Rd topics, used by the widget).
#'
#' @inheritParams funtangle_data
#' @param include_deps Add the functions used from other packages as nodes,
#'   with `"external"` edges to them.
#' @return A `funtangle_graph`, which is a [tidygraph::tbl_graph()].
#' @seealso [funtangle_files()] for the same network between files,
#'   [funtangle()] to explore it interactively.
#' @export
#' @examples
#' library(tidygraph)
#' g <- funtangle_graph("shapes", path = funtangle_example())
#' g
#'
#' # the exported functions, with how often they are called
#' g |>
#'   mutate(calls_in = centrality_degree(mode = "in", weights = weight)) |>
#'   filter(exported) |>
#'   as_tibble()
funtangle_graph <- function(package,
                            source = c("auto", "installed", "cran", "bioc", "universe", "github", "path"),
                            path = NULL,
                            version = NULL,
                            ref = NULL,
                            prefer_source = getOption("funtangle.prefer_source", FALSE),
                            include_base = FALSE,
                            include_code = TRUE,
                            include_deps = TRUE,
                            fetch_deps = getOption("funtangle.fetch_deps", TRUE),
                            tests = TRUE,
                            coverage = NULL,
                            repos = cran_repos(),
                            cache = TRUE) {
  d <- funtangle_data(package,
    source = source, path = path, version = version, ref = ref,
    prefer_source = prefer_source, include_base = include_base,
    include_code = include_code, fetch_deps = fetch_deps, tests = tests,
    coverage = coverage, repos = repos, cache = cache
  )
  as_funtangle_graph(d, include_deps = include_deps)
}

# Turn the analysis (a list, one entry per function) into a tbl_graph.
as_funtangle_graph <- function(d, include_deps = TRUE) {
  pkg <- d$package$name
  fns <- unname(d$functions)
  chr <- function(field) {
    vapply(fns, function(f) {
      v <- f[[field]]
      if (length(v) == 1L && !is.na(v)) as.character(v) else NA_character_
    }, "")
  }
  int <- function(field) vapply(fns, function(f) as.integer(f[[field]] %||% NA)[1], 0L)
  dbl <- function(field) vapply(fns, function(f) as.numeric(f[[field]] %||% NA)[1], 0)
  lgl <- function(field) vapply(fns, function(f) as.logical(f[[field]] %||% NA)[1], NA)

  nodes <- tibble::tibble(
    name = chr("name"),
    package = rep(pkg, length(fns)),
    internal = rep(TRUE, length(fns)),
    kind = chr("kind"),
    exported = lgl("exported"),
    file = chr("file"),
    line = int("line"),
    loc = int("loc"),
    n_args = int("n_args"),
    args = chr("args"),
    complexity = int("complexity"),
    unused = lgl("unused"),
    tested = chr("tested"),
    coverage = dbl("coverage"),
    generic = chr("generic"),
    class = chr("class"),
    dispatched_from = vapply(fns, function(f) {
      x <- f$dispatched_from
      if (length(x)) paste(x, collapse = ", ") else NA_character_
    }, ""),
    r6_class = chr("r6_class"),
    visibility = chr("visibility"),
    defined_by = chr("defined_by"),
    created_by = chr("created_by"),
    topic = chr("topic"),
    code = chr("code")
  )

  edge_rows <- function(from, to, type, weight) {
    tibble::tibble(
      from = as.character(from), to = as.character(to),
      type = rep(type, length(from)), weight = as.integer(weight)
    )
  }
  calls <- lapply(fns, function(f) {
    edge_rows(rep(f$name, length(f$calls)), f$calls, "call", f$calls_n %||% rep(1L, length(f$calls)))
  })
  dispatch <- lapply(fns, function(f) {
    to <- intersect(f$dispatches, nodes$name)
    edge_rows(rep(f$name, length(to)), to, "dispatch", rep(1L, length(to)))
  })
  external <- list()
  if (include_deps) {
    ext_names <- unique(unlist(lapply(fns, `[[`, "external")))
    ext_names <- sort(ext_names %||% character())
    if (length(ext_names)) {
      ext_pkg <- sub("::.*$", "", ext_names)
      blank <- nodes[0, ][rep(NA_integer_, length(ext_names)), ]
      blank$name <- ext_names
      blank$package <- ext_pkg
      blank$internal <- FALSE
      nodes <- rbind(nodes, blank)
    }
    external <- lapply(fns, function(f) {
      edge_rows(rep(f$name, length(f$external)), f$external, "external",
        f$external_n %||% rep(1L, length(f$external)))
    })
  }
  edges <- do.call(rbind, c(list(edge_rows(character(), character(), "call", integer())),
    calls, dispatch, external))
  edges <- edges[edges$to %in% nodes$name, ]

  g <- tidygraph::tbl_graph(nodes = nodes, edges = edges, directed = TRUE, node_key = "name")
  info <- d$package
  info$deps <- lapply(d$deps, function(x) list(package = x$package, field = x$field))
  g <- igraph::set_graph_attr(g, "funtangle_package", info)
  g <- igraph::set_graph_attr(g, "funtangle_docs", d$docs)
  g <- igraph::set_graph_attr(g, "funtangle_level", "function")
  class(g) <- unique(c("funtangle_graph", class(g)))
  g
}

#' @export
print.funtangle_graph <- function(x, ...) {
  p <- igraph::graph_attr(x, "funtangle_package")
  level <- igraph::graph_attr(x, "funtangle_level") %||% "function"
  if (!is.null(p)) {
    cat(sprintf(
      "# funtangle %s graph: %s %s (%s)\n", level, p$name, p$version %||% "",
      p$source_detail %||% p$source %||% ""
    ))
  }
  NextMethod()
}

#' Collapse a funtangle graph to the files the functions live in
#'
#' Groups the functions of a [funtangle_graph()] by the R script they are
#' defined in. Each file becomes one node and the calls between files become
#' edges, so you can see how the package's files depend on one another. It
#' works on whatever is left of the graph, so you can filter functions first.
#'
#' @section Nodes:
#' `name` (the file, as in `R/<name>`), `internal`, `n_functions`,
#' `n_exported`, `loc` (lines of code, summed), `mean_complexity` and
#' `max_complexity`. With `include_deps = TRUE`, each dependency package used
#' is a node too (`internal = FALSE`).
#'
#' @section Edges:
#' `type` (`"call"`, `"dispatch"` or `"external"`), `weight` (call sites
#' summed over every function pair between the two files) and `n_pairs` (the
#' number of distinct caller-callee pairs).
#'
#' @param graph A [funtangle_graph()].
#' @param loops Keep calls between functions in the same file, as loops.
#' @param include_deps Add each dependency package as a node, with
#'   `"external"` edges from the files that use it.
#' @return A `funtangle_graph` with one node per file.
#' @export
#' @examples
#' g <- funtangle_graph("shapes", path = funtangle_example())
#' funtangle_files(g)
funtangle_files <- function(graph, loops = FALSE, include_deps = FALSE) {
  if (!inherits(graph, "tbl_graph")) {
    stop("`graph` must be a funtangle_graph().", call. = FALSE)
  }
  if (identical(igraph::graph_attr(graph, "funtangle_level"), "file")) {
    return(graph)
  }
  nodes <- tibble::as_tibble(graph, active = "nodes")
  edges <- tibble::as_tibble(graph, active = "edges")
  own <- nodes[nodes$internal & !is.na(nodes$file), ]
  if (!nrow(own)) {
    stop("No function has a file. Installed packages keep no file names; ",
      "use `prefer_source = TRUE` or a source copy.",
      call. = FALSE
    )
  }

  file_nodes <- own |>
    dplyr::group_by(name = .data$file) |>
    dplyr::summarise(
      internal = TRUE,
      n_functions = dplyr::n(),
      n_exported = sum(.data$exported %in% TRUE),
      loc = sum(.data$loc, na.rm = TRUE),
      mean_complexity = round(mean(.data$complexity, na.rm = TRUE), 1),
      max_complexity = max(.data$complexity, na.rm = TRUE)
    )

  # where each end of an edge goes: its file, or the package for a dependency
  place <- ifelse(nodes$internal, nodes$file, if (include_deps) nodes$package else NA_character_)
  edges$from <- place[edges$from]
  edges$to <- place[edges$to]
  edges <- edges[!is.na(edges$from) & !is.na(edges$to), ]
  if (!loops) edges <- edges[edges$from != edges$to, ]
  file_edges <- edges |>
    dplyr::group_by(.data$from, .data$to, .data$type) |>
    dplyr::summarise(weight = sum(.data$weight), n_pairs = dplyr::n(), .groups = "drop")

  if (include_deps) {
    dep_names <- setdiff(unique(file_edges$to[file_edges$type == "external"]), file_nodes$name)
    if (length(dep_names)) {
      file_nodes <- dplyr::bind_rows(file_nodes, tibble::tibble(name = sort(dep_names), internal = FALSE))
    }
  }

  g <- tidygraph::tbl_graph(nodes = file_nodes, edges = file_edges, directed = TRUE, node_key = "name")
  for (a in c("funtangle_package", "funtangle_docs")) {
    g <- igraph::set_graph_attr(g, a, igraph::graph_attr(graph, a))
  }
  g <- igraph::set_graph_attr(g, "funtangle_level", "file")
  class(g) <- unique(c("funtangle_graph", class(g)))
  g
}
