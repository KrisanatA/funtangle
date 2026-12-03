#' The example package
#'
#' funtangle ships the source of a small package, *shapes*, written to show
#' what funtangle finds: S3 generics and methods, an S4 class with a generic,
#' R6 classes (one inheriting from the other), function factories, a complex
#' function, dead code, Rd documentation and tests.
#'
#' `funtangle_example()` returns the path to its source.
#' `funtangle_example("coverage")` returns the line coverage covr measured
#' for its tests (`as.data.frame(covr::package_coverage())`, saved with the
#' package so that the examples need neither covr nor a test run).
#'
#' @param what `"source"` for the path to the package source, or
#'   `"coverage"` for its coverage table.
#' @return A path, or a data frame with columns `filename`, `functions`,
#'   `first_line`, `last_line` and `value`, ready for the `coverage`
#'   argument of [funtangle_graph()].
#' @export
#' @examples
#' shapes <- funtangle_graph("shapes", path = funtangle_example())
#' shapes
#'
#' # with the coverage of its tests
#' shapes <- funtangle_graph("shapes",
#'   path = funtangle_example(),
#'   coverage = funtangle_example("coverage")
#' )
#' tibble::as_tibble(shapes)[, c("name", "tested", "coverage")]
funtangle_example <- function(what = c("source", "coverage")) {
  what <- match.arg(what)
  if (what == "source") {
    return(system.file("examples", "shapes", package = "funtangle", mustWork = TRUE))
  }
  f <- system.file("examples", "shapes-coverage.csv", package = "funtangle", mustWork = TRUE)
  utils::read.csv(f, comment.char = "#", stringsAsFactors = FALSE)
}
