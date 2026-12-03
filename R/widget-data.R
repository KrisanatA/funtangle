# Converting a funtangle_graph into the data the widget's JavaScript reads.
#
# The browser wants, per package:
#   package    package-level information (name, version, totals, ...)
#   functions  one record per function, keyed by name, with its calls,
#              callers, dispatch links and dependency calls as name vectors
#   deps       per dependency package: the functions used and their callers
#   docs       Rd topics
#   files      the file-level network: list(nodes = records, edges = records)
#
# Totals are recomputed from the graph, so a filtered graph is described as it
# is, not as the package was.

graph_to_widget <- function(graph) {
  info <- igraph::graph_attr(graph, "funtangle_package") %||% list(name = "graph")
  level <- igraph::graph_attr(graph, "funtangle_level") %||% "function"
  nodes <- tibble::as_tibble(graph, active = "nodes")
  edges <- tibble::as_tibble(graph, active = "edges")
  edges$from <- nodes$name[edges$from]
  edges$to <- nodes$name[edges$to]

  if (level == "file") {
    own <- nodes[nodes$internal, ]
    info <- info[setdiff(names(info), c(
      "kinds", "n_unused", "n_tested", "n_dispatch", "mean_complexity", "n_test_files", "coverage", "deps"
    ))]
    info$n_functions <- sum(own$n_functions)
    info$n_exported <- sum(own$n_exported)
    info$total_loc <- sum(own$loc)
    info$n_edges <- sum(edges$weight[edges$type == "call"])
    info$mean_complexity <- NA_real_
    info$coverage <- NA_real_
    return(list(
      package = info, functions = structure(list(), names = character()), deps = list(),
      docs = igraph::graph_attr(graph, "funtangle_docs") %||% list(),
      files = file_records(nodes, edges)
    ))
  }

  own <- nodes[nodes$internal, ]
  by <- function(type, key, value) {
    e <- edges[edges$type == type, ]
    split(e[[value]], factor(e[[key]], levels = own$name))
  }
  calls <- by("call", "from", "to")
  calls_n <- split(edges$weight[edges$type == "call"],
    factor(edges$from[edges$type == "call"], levels = own$name))
  callers <- by("call", "to", "from")
  dispatches <- by("dispatch", "from", "to")
  dispatched_by <- by("dispatch", "to", "from")
  external <- by("external", "from", "to")

  cols <- as.list(own)
  functions <- lapply(seq_len(nrow(own)), function(i) {
    f <- lapply(cols, `[[`, i)
    nm <- f$name
    f$s3 <- identical(f$kind, "s3_method")
    f$dispatched_from <- if (is.na(f$dispatched_from)) character() else strsplit(f$dispatched_from, ", ", fixed = TRUE)[[1]]
    f$calls <- sort(calls[[nm]])
    f$calls_n <- calls_n[[nm]][order(calls[[nm]])]
    f$callers <- sort(unique(callers[[nm]]))
    f$dispatches <- sort(dispatches[[nm]])
    f$dispatched_by <- sort(dispatched_by[[nm]])
    f$external <- sort(external[[nm]])
    f$fan_in <- length(unique(c(setdiff(f$callers, nm), f$dispatched_by)))
    f$fan_out <- length(setdiff(f$calls, nm)) + length(f$external)
    f
  })
  names(functions) <- own$name

  # dependency boxes
  ext <- edges[edges$type == "external", ]
  ext_pkg <- nodes$package[match(ext$to, nodes$name)]
  fields <- vapply(info$deps %||% list(), function(d) d$field %||% NA_character_, "")
  names(fields) <- vapply(info$deps %||% list(), `[[`, "", "package")
  deps <- lapply(sort(unique(ext_pkg)), function(p) {
    e <- ext[ext_pkg == p, ]
    fns <- sort(unique(e$to))
    list(
      package = p,
      field = if (p %in% names(fields)) fields[[p]] else NA_character_,
      functions = lapply(fns, function(fn) {
        list(name = sub("^[^:]*::", "", fn), callers = sort(unique(e$from[e$to == fn])))
      })
    )
  })

  kinds <- c("function", "s3_generic", "s3_method", "s4_generic", "s4_method", "r6_method")
  info$n_functions <- nrow(own)
  info$n_exported <- sum(own$exported %in% TRUE)
  info$total_loc <- sum(own$loc, na.rm = TRUE)
  info$n_edges <- sum(edges$type == "call")
  info$n_dispatch <- sum(edges$type == "dispatch")
  info$n_unused <- sum(own$unused %in% TRUE)
  info$n_tested <- sum(own$tested %in% c("direct", "indirect"))
  info$mean_complexity <- if (nrow(own)) round(mean(own$complexity, na.rm = TRUE), 1) else NA_real_
  info$kinds <- as.list(table(factor(own$kind, levels = kinds)))
  info$deps <- NULL

  files <- tryCatch(
    {
      fg <- funtangle_files(graph, include_deps = TRUE)
      fe <- tibble::as_tibble(fg, active = "edges")
      fn <- tibble::as_tibble(fg, active = "nodes")
      fe$from <- fn$name[fe$from]
      fe$to <- fn$name[fe$to]
      file_records(fn, fe, own)
    },
    error = function(e) NULL
  )

  list(
    package = info,
    functions = functions,
    deps = deps,
    docs = igraph::graph_attr(graph, "funtangle_docs") %||% list(),
    files = files
  )
}

# Row-wise records for the file view; with `own`, each file lists its functions.
file_records <- function(nodes, edges, own = NULL) {
  rows <- function(df) {
    cols <- as.list(df)
    lapply(seq_len(nrow(df)), function(i) lapply(cols, `[[`, i))
  }
  n <- rows(nodes)
  if (!is.null(own)) {
    n <- lapply(n, function(r) {
      r$functions <- sort(own$name[own$file %in% r$name])
      r
    })
  }
  list(nodes = n, edges = rows(edges))
}
