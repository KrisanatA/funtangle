toy <- function() {
  funtangle_data("toypkg", path = test_path("fixtures", "toypkg"))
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
  w <- funtangle(list(toy(), funtangle_data("tools", include_code = FALSE)))
  expect_equal(names(w$x$packages), c("toypkg", "tools"))
  expect_error(funtangle(42), "package names or funtangle_data")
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
  w <- funtangle(funtangle_data("shapes", path = funtangle_example()),
    colour_by = "complexity", focus = "classify"
  )
  expect_equal(w$x$options$colour_by, "complexity")
  expect_equal(w$x$options$focus, "classify")
  expect_error(funtangle("shapes", colour_by = "rainbow"))
})
