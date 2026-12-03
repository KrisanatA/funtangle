toy <- function(...) {
  funtangle_data("toypkg", path = test_path("fixtures", "toypkg"), cache = FALSE, ...)
}

test_that("functions are collected from source, including chained assignments", {
  d <- toy()
  expect_s3_class(d, "funtangle_data")
  expect_setequal(
    names(d$functions),
    c("top", "helper", "passed", "recurse", "print.toy", "a", "b", "unused")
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

test_that("calls into dependencies are resolved through the NAMESPACE", {
  d <- toy()
  ext <- d$functions$top$external
  expect_true("stats::median" %in% ext) # importFrom
  expect_true("tools::file_ext" %in% ext) # import(tools)
  expect_false(any(startsWith(ext, "utils::"))) # base/default pkg not declared
  deps <- vapply(d$deps, `[[`, "", "package")
  expect_setequal(deps, c("stats", "tools"))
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
  expect_match(f$top$code, "^top <- function")
  expect_true(is.na(toy(include_code = FALSE)$functions$top$code))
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

test_that("as.data.frame and print methods work", {
  d <- toy()
  df <- as.data.frame(d)
  expect_equal(nrow(df), 8)
  expect_named(df, c("name", "exported", "loc", "n_args", "n_calls", "n_callers", "n_external", "file"))
  expect_output(print(d), "toypkg 0.0.1")
})

test_that("bad input is rejected", {
  expect_error(funtangle_data(c("a", "b")), "single package name")
  expect_error(funtangle_data("nope", path = tempdir()), "No DESCRIPTION")
})

test_that("text that is not valid UTF-8 is repaired, not fatal", {
  bad <- "x <- \"caf\xe9\""
  expect_false(validUTF8(bad))
  expect_equal(count_loc(c("  # comment", bad, "", "  y")), 2)
  expect_true(validUTF8(clean_utf8(bad)))
  expect_equal(clean_utf8("ok"), "ok")
})

test_that("syntax such as `{`, `<-` and `if` is not reported as a call", {
  fun <- quote(function(x) {
    y <- helper(x)
    if (y) stop("no")
    y[1] + `%||%`(x, y)
  })
  refs <- find_references(fun[[2]], fun[[3]])
  expect_setequal(refs$calls, c("helper", "%||%"))
})
