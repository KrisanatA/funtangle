toy <- function(...) {
  funtangle_data("toypkg", path = test_path("fixtures", "toypkg"), cache = FALSE, ...)
}

test_that("functions are collected from source, of every kind", {
  d <- toy()
  expect_s3_class(d, "funtangle_data")
  expect_setequal(
    names(d$functions),
    c(
      "top", "helper", "passed", "recurse", "print.toy", "a", "b", "unused",
      "area", "area.square", "area.default",
      "describe", "describe,numeric", "show,toyclass", "validity,toyclass",
      "Counter$initialize", "Counter$add", "Counter$reset", "SubCounter$add",
      "make_counter", "assigned_fn", "make_adder", "add_two", "vec_helper",
      "shadow", "uses_before_local", "dead_helper", ".onLoad",
      "vec_cast.toy.toy", "s3_register"
    )
  )
  expect_equal(d$package$name, "toypkg")
  expect_equal(d$package$source, "path")
})

test_that("internal calls are found, including functions passed by name", {
  f <- toy()$functions
  expect_setequal(f$top$calls, c("helper", "passed"))
  expect_true("top" %in% f$helper$callers)
  expect_true("print.toy" %in% f$helper$callers)
  expect_equal(f$recurse$calls, "recurse")
  expect_equal(f$a$calls, "helper") # do.call("helper", ...)
})

test_that("formulas, quote() and $ do not count as calls", {
  f <- toy()$functions
  expect_length(f$unused$calls, 0)
})

test_that("a local only shadows a function where it is in scope", {
  f <- toy()$functions
  # passed() is a local function; helper is a local number, so helper() is ours
  expect_setequal(f$shadow$calls, c("helper", "recurse"))
  # lapply(x, passed) runs before the local `passed` is assigned
  expect_equal(f$uses_before_local$calls, "passed")
})

test_that("calls into dependencies are resolved through the NAMESPACE", {
  d <- toy()
  ext <- d$functions$top$external
  expect_true("stats::median" %in% ext) # importFrom
  expect_true("tools::file_ext" %in% ext) # import(tools)
  expect_false(any(startsWith(ext, "utils::"))) # base/default pkg not declared
  deps <- vapply(d$deps, `[[`, "", "package")
  expect_true(all(c("stats", "tools") %in% deps))
  stats_dep <- d$deps[[which(deps == "stats")]]
  expect_equal(stats_dep$field, "Imports")
  expect_equal(stats_dep$functions[[1]]$name, "median")
})

test_that("include_base adds default-package calls", {
  ext <- toy(include_base = TRUE)$functions$top$external
  expect_true("utils::head" %in% ext)
  expect_true("base::lapply" %in% ext)
})

test_that("exports, S3 methods and metadata are recorded", {
  f <- toy()$functions
  expect_true(f$top$exported)
  expect_false(f$helper$exported)
  expect_true(f$print.toy$s3)
  expect_equal(f$top$n_args, 2L)
  expect_equal(f$top$args, "x, n = 2")
  expect_equal(f$top$file, "code.R")
  expect_equal(f$top$line, 2L)
  expect_equal(f$top$loc, 7) # blank and comment lines are not counted
  expect_match(f$top$code, "^function\\(x, n = 2\\)")
  expect_true(is.na(toy(include_code = FALSE)$functions$top$code))
})

test_that("S3 generics are linked to their methods", {
  f <- toy()$functions
  expect_equal(f$area$kind, "s3_generic")
  expect_setequal(f$area$dispatches, c("area.square", "area.default"))
  expect_equal(f$area.square$kind, "s3_method")
  expect_equal(f$area.square$generic, "area")
  expect_equal(f$area.square$class, "square")
  expect_equal(f$area.square$dispatched_by, "area")
  expect_equal(f$area.default$dispatched_by, "area") # not in the NAMESPACE
  expect_equal(f$print.toy$dispatched_from, "base::print")
  # registered at run time by s3_register() in .onLoad()
  expect_equal(f$vec_cast.toy.toy$kind, "s3_method")
  expect_equal(f$vec_cast.toy.toy$dispatched_from, "vctrs::vec_cast")
  expect_false(f$vec_cast.toy.toy$unused)
})

test_that("S4 generics, methods and validity functions are found", {
  f <- toy()$functions
  expect_equal(f$describe$kind, "s4_generic")
  expect_equal(f[["describe,numeric"]]$kind, "s4_method")
  expect_equal(f[["describe,numeric"]]$dispatched_by, "describe")
  expect_equal(f[["describe,numeric"]]$calls, "helper")
  expect_equal(f$describe$dispatches, "describe,numeric")
  expect_equal(f[["show,toyclass"]]$dispatched_from, "methods::show")
  expect_equal(f[["validity,toyclass"]]$dispatched_from, "methods::validObject")
})

test_that("R6 methods are found and self/private/super calls resolved", {
  f <- toy()$functions
  init <- f[["Counter$initialize"]]
  expect_equal(init$kind, "r6_method")
  expect_equal(init$r6_class, "Counter")
  expect_equal(init$visibility, "public")
  expect_equal(init$calls, "Counter$reset")
  expect_equal(f[["Counter$reset"]]$visibility, "private")
  expect_equal(f[["SubCounter$add"]]$calls, "Counter$add") # super$add()
  expect_equal(f$make_counter$calls, "Counter$initialize") # Counter$new()
})

test_that("assign() and function factories define functions", {
  f <- toy()$functions
  expect_equal(f$assigned_fn$defined_by, "assign")
  expect_equal(f$assigned_fn$calls, "helper")
  expect_equal(f$add_two$defined_by, "factory")
  expect_equal(f$add_two$created_by, "make_adder")
  expect_equal(f$vec_helper$created_by, "Vectorize")
  expect_equal(f$vec_helper$calls, "passed")
})

test_that("complexity, fan-in and fan-out are measured", {
  f <- toy()$functions
  expect_equal(f$top$complexity, 1L)
  expect_equal(f$recurse$complexity, 2L) # one if()
  expect_equal(f$top$fan_out, 4L) # helper, passed, median, file_ext
  expect_equal(f$top$fan_in, 0L)
  expect_equal(f$recurse$fan_in, 1L) # shadow(); calling itself does not count
  expect_gte(f$helper$fan_in, 4L)
  expect_equal(f$area.square$fan_in, 1L) # dispatched to by area()
})

test_that("functions nothing reaches are flagged as unused", {
  d <- toy()
  unused <- names(Filter(function(z) isTRUE(z$unused), d$functions))
  expect_true(all(c("dead_helper", "uses_before_local", "vec_helper", "unused") %in% unused))
  expect_false(any(c(
    "top", "helper", "area.square", "describe,numeric", "Counter$reset",
    ".onLoad", "s3_register", "show,toyclass"
  ) %in% unused))
  expect_equal(d$package$n_unused, length(unused))
})

test_that("functions the tests use are marked, directly or through calls", {
  d <- toy()
  f <- d$functions
  expect_equal(f$top$tested, "direct")
  expect_equal(f$helper$tested, "direct") # toypkg:::helper()
  expect_equal(f$passed$tested, "indirect") # via top()
  expect_equal(f[["Counter$initialize"]]$tested, "direct") # Counter$new()
  expect_equal(f[["Counter$reset"]]$tested, "indirect")
  expect_equal(f$dead_helper$tested, "none")
  expect_equal(d$package$n_test_files, 1L)
  expect_true(all(is.na(vapply(toy(tests = FALSE)$functions, `[[`, "", "tested"))))
})

test_that("a coverage table is mapped onto functions", {
  cov <- data.frame(
    functions = c("top", "top", "top", "helper", "dead_helper", ""),
    value = c(1, 0, 3, 2, 0, 5)
  )
  expect_equal(
    coverage_by_function(cov),
    c(dead_helper = 0, helper = 100, top = 66.7)
  )
  d <- toy(coverage = cov)
  expect_equal(d$functions$top$coverage, 66.7)
  expect_equal(d$functions$dead_helper$coverage, 0)
  expect_true(is.na(d$functions$passed$coverage))
  expect_null(coverage_by_function(NULL))
  expect_error(coverage_by_function(data.frame(x = 1)), "functions")
})

test_that("Rd documentation is parsed and linked by alias", {
  d <- toy()
  expect_equal(d$functions$top$topic, "top")
  expect_equal(d$functions$helper$topic, "top")
  doc <- d$docs$top
  expect_equal(doc$title, "The Top Function")
  expect_equal(doc$description, c("Calls `helper()` and friends.", "Second paragraph."))
  expect_equal(doc$arguments[[1]]$name, "x")
  expect_equal(doc$arguments[[1]]$text, "Input, a `numeric` vector.")
  expect_equal(doc$value, "A list.")
})

test_that("installed packages can be analysed", {
  d <- funtangle_data("tools", include_code = FALSE)
  expect_gt(d$package$n_functions, 100)
  expect_true(d$functions$Rd_db$exported)
  expect_equal(d$package$source, "installed")
})

test_that("installed R6 classes and S4 methods are collected", {
  skip_if_not_installed("R6")
  d <- funtangle_data("R6", include_code = FALSE)
  expect_true("R6Class" %in% names(d$functions))
})

test_that("as.data.frame and print methods work", {
  d <- toy()
  df <- as.data.frame(d)
  expect_equal(nrow(df), length(d$functions))
  expect_named(df, c(
    "name", "kind", "exported", "loc", "complexity", "n_args", "n_calls",
    "n_callers", "n_external", "fan_in", "fan_out", "unused", "tested",
    "coverage", "file"
  ))
  expect_output(print(d), "toypkg 0.0.1")
  expect_output(print(d), "unused")
})

test_that("bad input is rejected", {
  expect_error(funtangle_data(c("a", "b")), "single package")
  expect_error(funtangle_data("nope", path = tempdir()), "No DESCRIPTION")
})

test_that("text that is not valid UTF-8 is repaired, not fatal", {
  bad <- "x <- \"caf\xe9\""
  expect_false(validUTF8(bad))
  expect_equal(count_loc(c("  # comment", bad, "", "  y")), 2)
  expect_true(validUTF8(clean_utf8(bad)))
  expect_equal(clean_utf8("ok"), "ok")
})

test_that("call sites per callee are kept alongside the calls", {
  f <- toy()$functions
  for (fn in f) {
    expect_length(fn$calls_n, length(fn$calls))
    expect_true(all(fn$calls_n >= 1L))
    expect_length(fn$external_n, length(fn$external))
  }
})
