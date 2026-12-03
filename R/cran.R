#' List package names available to search
#'
#' `cran_packages()` returns the names of all packages on CRAN (or another
#' CRAN-like repository); pass it to the `choices` argument of [funtangle()] to
#' let people search the whole of CRAN from a Shiny app. The list is fetched
#' once per R session and then cached.
#'
#' @param repos CRAN-like repository URL.
#' @param refresh Fetch the list again even if it is cached.
#' @return A sorted character vector of package names.
#' @export
#' @examples
#' \dontrun{
#' length(cran_packages())
#' }
cran_packages <- function(repos = cran_repos(), refresh = FALSE) {
  if (refresh) .ft_cache$misc[[paste0("ap:", repos)]] <- NULL
  sort(unique(rownames(repo_index(repos))))
}

#' @rdname cran_packages
#' @export
installed_packages <- function() {
  sort(unique(rownames(utils::installed.packages())))
}

#' The repository used to search and download packages
#'
#' Uses the `funtangle.repos` option if set, then the CRAN entry of the
#' `repos` option, falling back to the cloud mirror.
#' @return A single repository URL.
#' @export
cran_repos <- function() {
  r <- getOption("funtangle.repos")
  if (!is.null(r)) {
    return(r)
  }
  r <- getOption("repos")[["CRAN"]]
  if (is.null(r) || is.na(r) || r == "@CRAN@") "https://cloud.r-project.org" else r
}
