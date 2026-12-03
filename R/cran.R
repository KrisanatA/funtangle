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
  key <- paste0("pkgs:", repos)
  if (!refresh && !is.null(.ft_cache$misc[[key]])) {
    return(.ft_cache$misc[[key]])
  }
  ap <- utils::available.packages(repos = repos, type = "source")
  out <- sort(unique(rownames(ap)))
  .ft_cache$misc[[key]] <- out
  out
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

fetch_cran_source <- function(package, repos) {
  cache_dir <- getOption("funtangle.cache_dir", file.path(tempdir(), "funtangle"))
  dest <- file.path(cache_dir, "src")
  pkg_dir <- file.path(dest, package)
  if (file.exists(file.path(pkg_dir, "DESCRIPTION"))) {
    return(pkg_dir)
  }
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  if (!package %in% cran_packages(repos)) {
    stop(sprintf("Package '%s' is not available from %s.", package, repos), call. = FALSE)
  }
  ap <- utils::available.packages(repos = repos, type = "source")
  res <- utils::download.packages(package,
    destdir = dest, available = ap, repos = repos, type = "source", quiet = TRUE
  )
  if (!NROW(res)) {
    stop(sprintf("Could not download '%s' from %s.", package, repos), call. = FALSE)
  }
  tarball <- res[1, 2]
  utils::untar(tarball, exdir = dest)
  unlink(tarball)
  if (!file.exists(file.path(pkg_dir, "DESCRIPTION"))) {
    stop(sprintf("Unpacking '%s' failed.", package), call. = FALSE)
  }
  pkg_dir
}
