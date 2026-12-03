# a comment
top <- function(x, n = 2) {
  y <- helper(x)
  z <- lapply(y, passed)
  m <- median(y)
  file_ext("a.txt")
  utils::head(z, n)
}

helper <- function(x) {
  x * 2
}

passed <- function(v) v

recurse <- function(n) if (n <= 0) 0 else recurse(n - 1)

print.toy <- function(x, ...) {
  helper(1)
  invisible(x)
}

a <- b <- function() do.call("helper", list(1))

unused <- function(top) {
  top$helper
  f <- ~ helper(x)
  quote(helper())
}
