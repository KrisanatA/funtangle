shapes <- function(...) {
  analyse_package("shapes", path = funtangle_example(), cache = FALSE, ...)
}

test_that("the example package shows every kind of function", {
  d <- shapes()
  kinds <- unlist(d$package$kinds)
  expect_true(all(c("s3_generic", "s3_method", "s4_generic", "s4_method", "r6_method") %in%
    names(kinds[kinds > 0])))
  f <- d$functions
  expect_setequal(f$area$dispatches, c("area.circle", "area.rectangle", "area.default"))
  expect_true(f$corners$exported) # exportMethods() exports the generic
  expect_equal(f[["GridCanvas$add"]]$calls, c("Canvas$add", "GridCanvas$snap"))
  expect_equal(f$double_size$created_by, "scaler")
  expect_equal(f$classify$complexity, 9L)
  expect_setequal(names(Filter(function(z) z$unused, f)), c("area_from_radius", "old_describe"))
})

test_that("covr rows are matched to functions by position, then by name", {
  cov <- funtangle_example("coverage")
  expect_named(cov, c("filename", "functions", "first_line", "last_line", "value"))
  d <- shapes(coverage = cov)
  f <- d$functions
  # covr calls both of these "add"; their lines tell them apart
  expect_equal(f[["Canvas$add"]]$coverage, 100)
  expect_equal(f[["GridCanvas$add"]]$coverage, 0)
  expect_equal(f[["Canvas$check"]]$coverage, 50)
  expect_equal(f[["corners,Polygon"]]$coverage, 0) # "corners,Polygon-method"
  # reachable from the tests, but never actually run by them
  expect_equal(f$area.default$tested, "indirect")
  expect_equal(f$area.default$coverage, 0)
  expect_true(is.na(f$double_size$coverage))

  # without file and line columns, names alone: unique R6 names still match
  by_name <- coverage_by_function(cov[c("functions", "value")], d$functions)
  expect_equal(by_name[["Canvas$total_area"]], 100)
  expect_false("Canvas$add" %in% names(by_name)) # ambiguous
})
