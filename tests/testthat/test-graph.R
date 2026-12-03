toy_graph <- function(...) {
  funtangle_graph("toypkg", path = test_path("fixtures", "toypkg"), cache = FALSE, ...)
}
shapes_graph <- function(...) {
  funtangle_graph("shapes", path = funtangle_example(), cache = FALSE, ...)
}
nodes_of <- function(g) tibble::as_tibble(tidygraph::activate(g, "nodes"))
edges_of <- function(g) {
  e <- tibble::as_tibble(tidygraph::activate(g, "edges"))
  n <- nodes_of(g)$name
  e$from <- n[e$from]
  e$to <- n[e$to]
  e
}

test_that("funtangle_graph() returns a tbl_graph with one node per function", {
  g <- toy_graph()
  expect_s3_class(g, "funtangle_graph")
  expect_s3_class(g, "tbl_graph")
  n <- nodes_of(g)
  expect_false(anyDuplicated(n$name) > 0)
  expect_true(all(c("top", "helper", "passed", "recurse", "print.toy") %in% n$name))
  expect_true(all(c(
    "name", "package", "internal", "kind", "exported", "file", "line", "loc",
    "n_args", "complexity", "unused", "tested", "coverage"
  ) %in% names(n)))
  expect_false(any(vapply(n, is.list, NA))) # tidy: no list columns
  expect_false(any(c("fan_in", "fan_out") %in% names(n))) # computable from the graph
})

test_that("node metadata matches the function", {
  n <- nodes_of(toy_graph())
  top <- n[n$name == "top", ]
  expect_equal(top$n_args, 2L)
  expect_equal(top$file, "code.R")
  expect_true(top$loc >= 6L)
  expect_true(top$exported)
})

test_that("calls become weighted edges, with loops for recursion", {
  e <- edges_of(toy_graph())
  calls <- e[e$type == "call", ]
  expect_true(any(calls$from == "top" & calls$to == "helper"))
  expect_true(any(calls$from == "top" & calls$to == "passed"))
  expect_true(any(calls$from == "recurse" & calls$to == "recurse"))
  expect_true(all(calls$weight >= 1L))
})

test_that("edge weight counts call sites", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "R"))
  writeLines(c("Package: multi", "Version: 0.0.1"), file.path(dir, "DESCRIPTION"))
  writeLines("export(f)", file.path(dir, "NAMESPACE"))
  writeLines(c(
    "f <- function(x) { g(x); g(x + 1); g(2); h(x) }",
    "g <- function(x) x", "h <- function(x) x"
  ), file.path(dir, "R", "f.R"))
  e <- edges_of(funtangle_graph("multi", path = dir, cache = FALSE))
  expect_equal(e$weight[e$from == "f" & e$to == "g"], 3L)
  expect_equal(e$weight[e$from == "f" & e$to == "h"], 1L)
})

test_that("dependency functions are nodes with external edges", {
  g <- toy_graph()
  n <- nodes_of(g)
  e <- edges_of(g)
  expect_true("tools::file_ext" %in% n$name)
  ext <- n[n$name == "tools::file_ext", ]
  expect_false(ext$internal)
  expect_equal(ext$package, "tools")
  expect_true(any(e$type == "external" & e$from == "top" & e$to == "tools::file_ext"))

  n2 <- nodes_of(toy_graph(include_deps = FALSE))
  expect_true(all(n2$internal))
})

test_that("generics are linked to their methods by dispatch edges", {
  e <- edges_of(shapes_graph())
  d <- e[e$type == "dispatch", ]
  expect_true(any(d$from == "area" & d$to == "area.circle"))
})

test_that("package information and class survive tidygraph verbs", {
  g <- shapes_graph() |>
    tidygraph::activate("nodes") |>
    dplyr::filter(exported) |>
    dplyr::mutate(deg = tidygraph::centrality_degree(mode = "in", weights = weight))
  expect_s3_class(g, "funtangle_graph")
  expect_equal(igraph::graph_attr(g, "funtangle_package")$name, "shapes")
  expect_output(print(g), "funtangle function graph: shapes")
})

test_that("funtangle_files() makes one node per file, with summed metadata", {
  g <- shapes_graph()
  f <- funtangle_files(g)
  expect_s3_class(f, "funtangle_graph")
  expect_equal(igraph::graph_attr(f, "funtangle_level"), "file")
  n <- nodes_of(f)
  expect_setequal(n$name, c("canvas.R", "factories.R", "polygon.R", "shapes.R"))
  fn <- nodes_of(g)
  fn <- fn[fn$internal, ]
  expect_equal(sum(n$n_functions), nrow(fn))
  expect_equal(sum(n$loc), sum(fn$loc))
  expect_output(print(f), "funtangle file graph")
})

test_that("calls between files are summed into weighted edges", {
  g <- shapes_graph()
  fn <- nodes_of(g)
  e <- edges_of(g)
  e <- e[e$type == "call", ]
  file_of <- stats::setNames(fn$file, fn$name)
  across <- e[file_of[e$from] == "factories.R" & file_of[e$to] == "shapes.R", ]

  fe <- edges_of(funtangle_files(g))
  hit <- fe[fe$from == "factories.R" & fe$to == "shapes.R" & fe$type == "call", ]
  expect_equal(hit$weight, sum(across$weight))
  expect_equal(hit$n_pairs, nrow(across))
  expect_false(any(fe$from == fe$to))
  expect_true(any(edges_of(funtangle_files(g, loops = TRUE))$from ==
    edges_of(funtangle_files(g, loops = TRUE))$to))
})

test_that("funtangle_files() can add dependency packages and works after filtering", {
  g <- shapes_graph()
  f <- funtangle_files(g, include_deps = TRUE)
  n <- nodes_of(f)
  expect_true(all(c("methods", "stats", "tools") %in% n$name[!n$internal]))
  expect_true(any(edges_of(f)$type == "external"))

  only <- g |> tidygraph::activate("nodes") |> dplyr::filter(file %in% "canvas.R")
  expect_equal(nodes_of(funtangle_files(only))$name, "canvas.R")
})

test_that("funtangle_files() needs file names", {
  g <- funtangle_graph("tools", include_code = FALSE, tests = FALSE)
  skip_if(any(!is.na(nodes_of(g)$file)), "tools was installed with source references")
  expect_error(funtangle_files(g), "prefer_source")
})
