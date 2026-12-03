toy <- function() {
  funtangle_graph("toypkg", path = test_path("fixtures", "toypkg"))
}

test_that("funtangle() embeds packages and choices", {
  w <- funtangle(toy(), choices = c("zzz", "aaa"))
  expect_s3_class(w, "htmlwidget")
  expect_equal(names(w$x$packages), "toypkg")
  expect_equal(w$x$selected, "toypkg")
  expect_equal(w$x$choices, c("aaa", "toypkg", "zzz"))
  expect_equal(w$x$options$layout, "auto")
  expect_true(w$x$options$show_deps)
})

test_that("funtangle() accepts a list of data and package names", {
  w <- funtangle(list(toy(), funtangle_graph("tools", include_code = FALSE)))
  expect_equal(names(w$x$packages), c("toypkg", "tools"))
  expect_error(funtangle(42), "package names or funtangle_graph")
})

test_that("an empty widget can be created for Shiny", {
  w <- funtangle(NULL, choices = c("a", "b"))
  expect_length(w$x$packages, 0)
  expect_null(w$x$selected)
})

test_that("the widget data serialises to JSON", {
  w <- funtangle(toy())
  json <- htmlwidgets:::toJSON(w$x)
  expect_match(json, '"top"')
  expect_match(json, '"stats::median"')
})

test_that("Shiny bindings exist", {
  skip_if_not_installed("shiny")
  out <- funtangleOutput("web")
  expect_s3_class(out, "shiny.tag.list")
  expect_error(funtangle_proxy("web", session = NULL), "Shiny server")
})

test_that("colour_by and focus are passed to the widget", {
  w <- funtangle(funtangle_graph("shapes", path = funtangle_example()),
    colour_by = "complexity", focus = "classify"
  )
  expect_equal(w$x$options$colour_by, "complexity")
  expect_equal(w$x$options$focus, "classify")
  expect_error(funtangle("shapes", colour_by = "rainbow"))
})

test_that("the widget gets function records rebuilt from the graph", {
  w <- funtangle(toy())
  f <- w$x$packages$toypkg$functions
  expect_setequal(f$top$calls, c("helper", "passed"))
  expect_true("top" %in% f$helper$callers)
  expect_equal(f$top$fan_out, length(f$top$calls) + length(f$top$external))
  expect_true("stats::median" %in% f$top$external)
  deps <- vapply(w$x$packages$toypkg$deps, `[[`, "", "package")
  expect_true(all(c("stats", "tools") %in% deps))
  files <- w$x$packages$toypkg$files
  expect_setequal(vapply(files$nodes, `[[`, "", "name")[vapply(files$nodes, `[[`, NA, "internal")],
    c("code.R", "oop.R"))
})

test_that("a filtered graph is drawn as it is", {
  g <- toy() |> tidygraph::activate("nodes") |> dplyr::filter(name != "helper")
  p <- funtangle(g)$x$packages$toypkg
  expect_false("helper" %in% names(p$functions))
  expect_false("helper" %in% p$functions$top$calls)
  expect_equal(p$package$n_functions, length(p$functions))
})

test_that("a file graph can be embedded on its own", {
  g <- funtangle_files(funtangle_graph("shapes", path = funtangle_example()))
  p <- funtangle(g)$x$packages$shapes
  expect_length(p$functions, 0)
  expect_length(p$files$nodes, 4)
})

test_that("the initial view is passed to the widget", {
  expect_equal(funtangle(toy())$x$options$view, "functions")
  expect_equal(funtangle(toy(), view = "files")$x$options$view, "files")
  expect_error(funtangle(toy(), view = "modules"))
})

test_that("group is passed to the widget and checked", {
  d <- funtangle_graph("shapes", path = funtangle_example())
  expect_equal(funtangle(d)$x$options$group, "auto")
  expect_equal(funtangle(d, group = "cluster")$x$options$group, "cluster")
  expect_error(funtangle(d, group = "folder"))
})
