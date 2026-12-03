# S3: a generic with a registered and an unregistered method
area <- function(shape, ...) UseMethod("area")
area.square <- function(shape, ...) shape$side^2
area.default <- function(shape, ...) stop("unknown shape")

# S4
setGeneric("describe", function(obj) standardGeneric("describe"))
setMethod("describe", "numeric", function(obj) helper(obj))
setMethod("show", "toyclass", function(object) cat("toy\n"))
setValidity("toyclass", function(object) TRUE)

# R6, with inheritance
Counter <- R6::R6Class("Counter",
  public = list(
    count = 0,
    initialize = function() private$reset(),
    add = function(n = 1) {
      self$count <- self$count + n
      invisible(self)
    }
  ),
  private = list(
    reset = function() self$count <- 0
  )
)
SubCounter <- R6Class("SubCounter",
  inherit = Counter,
  public = list(
    add = function(n = 1) super$add(n * 2)
  )
)
make_counter <- function() Counter$new()

# assign() and function factories
assign("assigned_fn", function(x) helper(x))
make_adder <- function(n) function(x) x + n
add_two <- make_adder(2)
vec_helper <- Vectorize(function(a, b) passed(a))

# scoping
shadow <- function(x) {
  passed <- function(v) v # a local function shadows the package's passed()
  helper <- 1 # not a function, so helper() below is still the package's
  y <- passed(x)
  z <- helper(x)
  lapply(x, recurse)
}
uses_before_local <- function(x) {
  lapply(x, passed) # the package's passed(): the local comes later
  passed <- 2
  passed
}

dead_helper <- function() helper(1) # nothing reaches this

# run-time S3 registration (the rlang/vctrs pattern)
.onLoad <- function(libname, pkgname) {
  s3_register("vctrs::vec_cast", "toy.toy")
}
vec_cast.toy.toy <- function(x, to, ...) x
s3_register <- function(generic, class, method = NULL) invisible()
