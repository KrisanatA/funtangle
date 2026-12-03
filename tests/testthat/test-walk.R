refs_of <- function(fun) find_references(fun[[2]], fun[[3]])

test_that("syntax such as `{`, `<-` and `if` is not reported as a call", {
  refs <- refs_of(quote(function(x) {
    y <- helper(x)
    if (y) stop("no")
    y[1] + `%||%`(x, y)
  }))
  expect_setequal(refs$calls, c("helper", "%||%"))
  expect_named(refs, c(
    "calls", "symbols", "qualified", "members", "usemethod", "s3_register",
    "complexity", "counts"
  ), ignore.order = TRUE)
})

test_that("formals and local functions shadow calls; local values do not", {
  refs <- refs_of(quote(function(f, x) {
    g <- function(v) v
    n <- 1
    f(x)
    g(x)
    n(x)
  }))
  expect_equal(refs$calls, "n")
})

test_that("a local function only shadows calls made after it is assigned", {
  refs <- refs_of(quote(function(x) {
    early(x)
    early <- function(v) v
    early(x)
  }))
  expect_equal(refs$calls, "early")
})

test_that("a superassignment does not create a local", {
  refs <- refs_of(quote(function(x) {
    h <<- function() 1
    h()
  }))
  expect_equal(refs$calls, "h")
})

test_that("qualified calls, members and replacement functions are recorded", {
  refs <- refs_of(quote(function(x) {
    stats::median(x)
    self$add(1)
    private$reset()
    super$add(2)
    Gen$new()
    names(x) <- "a"
  }))
  expect_equal(refs$qualified, "stats::median")
  expect_setequal(refs$members, c("self:add", "private:reset", "super:add", "Gen$new"))
  expect_true("names<-" %in% refs$calls)
})

test_that("functions named in strings are calls", {
  refs <- refs_of(quote(function(x) {
    do.call("helper", list(x))
    match.fun("other")(x)
  }))
  expect_true(all(c("helper", "other") %in% refs$calls))
})

test_that("cyclomatic complexity counts decisions", {
  expect_equal(refs_of(quote(function(x) x))$complexity, 1L)
  expect_equal(refs_of(quote(function(x) if (x) 1 else 2))$complexity, 2L)
  expect_equal(refs_of(quote(function(x) {
    for (i in x) if (i && x || TRUE) next
    while (TRUE) break
    switch(x, a = 1, b = 2, 3)
  }))$complexity, 1L + 1L + 1L + 2L + 1L + 2L)
})

test_that("UseMethod and run-time S3 registration are captured", {
  expect_equal(refs_of(quote(function(x, ...) UseMethod("area")))$usemethod, "area")
  refs <- refs_of(quote(function(libname, pkgname) {
    s3_register("vctrs::vec_cast", "a.b")
    registerS3method("format", "a", format_a)
  }))
  expect_setequal(refs$s3_register, c("vctrs::vec_cast|a.b|", "format|a|format_a"))
})

test_that("functions returning functions are recognised as factories", {
  expect_true(returns_function(quote(function(x) x + 1)))
  expect_true(returns_function(quote({
    f <- function(y) y
    f
  })))
  expect_true(returns_function(quote(if (a) function() 1 else function() 2)))
  expect_false(returns_function(quote(x + 1)))
})

test_that("call sites are counted, not just recorded", {
  refs <- find_references(NULL, quote({
    a <- clean(x$a)
    b <- clean(x$b)
    lapply(y, clean)
    validate(pkg::f(a), pkg::f(b))
    self$add(1)
    self$add(2)
  }))
  expect_equal(refs$counts$calls[["clean"]], 2L)
  expect_equal(refs$counts$calls[["validate"]], 1L)
  expect_equal(refs$counts$symbols[["clean"]], 1L)
  expect_equal(refs$counts$qualified[["pkg::f"]], 2L)
  expect_equal(refs$counts$members[["self:add"]], 2L)
})
