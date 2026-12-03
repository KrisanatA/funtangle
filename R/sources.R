# Where package code comes from: specs, repositories and downloads.

source_types <- c("auto", "installed", "cran", "bioc", "universe", "github", "path")

# Turn the `package` argument (possibly a pak-style spec) plus the explicit
# arguments into one description of what to fetch:
#   "dplyr"                       auto: installed copy, else CRAN
#   "dplyr@1.0.0", "cran::dplyr@1.0.0"   a CRAN version (archived or current)
#   "bioc::Biobase"               Bioconductor
#   "universe::r-lib/cli"         an r-universe (owner/package)
#   "r-lib/cli", "github::r-lib/cli@v3.6.0", "owner/repo/subdir@ref"   GitHub
parse_spec <- function(package, source = "auto", version = NULL, ref = NULL) {
  spec <- list(
    source = source, package = package, version = version, ref = ref,
    repo = NA_character_, subdir = NA_character_, owner = NA_character_
  )
  x <- package
  if (grepl("::", x, fixed = TRUE)) {
    prefix <- sub("::.*$", "", x)
    x <- sub("^[^:]*::", "", x)
    want <- switch(prefix,
      cran = "cran", bioc = "bioc", github = "github", universe = "universe",
      stop(sprintf("Unknown source prefix '%s::'.", prefix), call. = FALSE)
    )
    if (source != "auto" && source != want) {
      stop(sprintf("`source = \"%s\"` contradicts '%s::'.", source, prefix), call. = FALSE)
    }
    spec$source <- want
  }
  if (grepl("@", x, fixed = TRUE)) {
    at <- sub("^[^@]*@", "", x)
    x <- sub("@.*$", "", x)
    if (grepl("/", x, fixed = TRUE) || identical(spec$source, "github")) {
      spec$ref <- spec$ref %||% at
    } else {
      spec$version <- spec$version %||% at
    }
  }
  if (grepl("/", x, fixed = TRUE)) {
    parts <- strsplit(x, "/", fixed = TRUE)[[1]]
    if (identical(spec$source, "universe")) {
      spec$owner <- parts[1]
      x <- parts[2]
    } else {
      if (spec$source == "auto") spec$source <- "github"
      if (spec$source != "github") {
        stop("Only GitHub specs can contain '/': use github::owner/repo.", call. = FALSE)
      }
      spec$repo <- paste(parts[1:2], collapse = "/")
      if (length(parts) > 2L) spec$subdir <- paste(parts[-(1:2)], collapse = "/")
      x <- NA_character_ # the package name comes from DESCRIPTION
    }
  }
  spec$package <- x
  if (!is.null(spec$version) && spec$source == "auto") spec$source <- "cran"
  spec
}

# Fetch a source directory for a spec; returns list(dir, detail, url).
fetch_source <- function(spec, repos) {
  switch(spec$source,
    cran = fetch_repo_source(spec$package, repos, spec$version, label = "CRAN"),
    bioc = fetch_repo_source(spec$package, bioc_repos(), spec$version, label = "Bioconductor"),
    universe = fetch_repo_source(spec$package, sprintf("https://%s.r-universe.dev", spec$owner),
      spec$version,
      label = paste0(spec$owner, ".r-universe.dev")
    ),
    github = fetch_github_source(spec$repo, spec$ref %||% "HEAD", spec$subdir),
    stop("Cannot fetch source for '", spec$source, "'.", call. = FALSE)
  )
}

#' The Bioconductor repository used by funtangle
#'
#' Uses the `funtangle.bioc_repos` option if set, otherwise the current
#' Bioconductor release.
#' @return A repository URL.
#' @export
bioc_repos <- function() {
  getOption("funtangle.bioc_repos", "https://bioconductor.org/packages/release/bioc")
}

cache_dir <- function(...) {
  root <- getOption("funtangle.cache_dir", file.path(tempdir(), "funtangle"))
  d <- file.path(root, ...)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

slug <- function(x) gsub("[^A-Za-z0-9._-]+", "_", x)

repo_index <- function(repos) {
  key <- paste0("ap:", repos)
  if (is.null(.ft_cache$misc[[key]])) {
    .ft_cache$misc[[key]] <- utils::available.packages(repos = repos, type = "source")
  }
  .ft_cache$misc[[key]]
}

# A package from a CRAN-like repository: the current release, or any earlier
# version from the repository's Archive/ folder.
fetch_repo_source <- function(package, repos, version = NULL, label = repos) {
  ap <- tryCatch(repo_index(repos), error = function(e) NULL)
  current <- if (!is.null(ap) && package %in% rownames(ap)) ap[package, "Version"]
  if (is.null(current) && is.null(version)) {
    stop(sprintf("Package '%s' is not available from %s.", package, label), call. = FALSE)
  }
  version <- version %||% current
  contrib <- if (!is.null(current)) ap[package, "Repository"] else utils::contrib.url(repos, "source")
  archived <- !identical(version, current)
  url <- if (archived) {
    sprintf("%s/Archive/%s/%s_%s.tar.gz", contrib, package, package, version)
  } else {
    sprintf("%s/%s_%s.tar.gz", contrib, package, version)
  }
  dest <- cache_dir("src", slug(repos), paste0(package, "_", version))
  dir <- file.path(dest, package)
  if (!file.exists(file.path(dir, "DESCRIPTION"))) {
    download_and_unpack(url, dest, what = sprintf("%s %s from %s", package, version, label))
  }
  list(
    dir = dir,
    detail = sprintf("%s %s%s", label, version, if (archived) " (archived)" else ""),
    version = version
  )
}

# A package from GitHub, at a branch, tag or commit (HEAD by default).
fetch_github_source <- function(repo, ref = "HEAD", subdir = NA_character_) {
  url <- sprintf("https://codeload.github.com/%s/tar.gz/%s", repo, ref)
  dest <- cache_dir("src", "github", slug(paste(repo, ref, sep = "@")))
  if (!length(list.dirs(dest, recursive = FALSE))) {
    download_and_unpack(url, dest, what = sprintf("%s@%s from GitHub", repo, ref))
  }
  top <- list.dirs(dest, recursive = FALSE)[1]
  dir <- if (is.na(subdir)) top else file.path(top, subdir)
  if (!file.exists(file.path(dir, "DESCRIPTION"))) {
    stop(sprintf("No DESCRIPTION in %s@%s%s.", repo, ref,
      if (is.na(subdir)) "" else paste0(" (", subdir, ")")
    ), call. = FALSE)
  }
  list(dir = dir, detail = sprintf("GitHub %s@%s", repo, ref), version = NULL)
}

download_and_unpack <- function(url, dest, what) {
  tarball <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(tarball), add = TRUE)
  ok <- tryCatch(
    utils::download.file(url, tarball, mode = "wb", quiet = TRUE) == 0L,
    error = function(e) FALSE, warning = function(w) FALSE
  )
  if (!ok || !file.exists(tarball) || file.size(tarball) == 0) {
    stop(sprintf("Could not download %s (%s).", what, url), call. = FALSE)
  }
  safe_untar(tarball, dest)
}

# Refuse archives whose entries would land outside `exdir`.
safe_untar <- function(tarball, exdir) {
  files <- quiet_untar(tarball, list = TRUE)
  bad <- startsWith(files, "/") | grepl("(^|/)\\.\\.(/|$)", files) | grepl("^[A-Za-z]:", files)
  if (any(bad)) {
    stop("Refusing to unpack an archive with unsafe paths: ", files[bad][1], call. = FALSE)
  }
  quiet_untar(tarball, exdir = exdir)
  invisible(exdir)
}

# GitHub tarballs carry a pax header that untar() warns about; it is harmless
quiet_untar <- function(tarball, ...) {
  withCallingHandlers(
    utils::untar(tarball, ..., tar = "internal"),
    warning = function(w) {
      if (grepl("pax global|invalid [ug]id", conditionMessage(w))) invokeRestart("muffleWarning")
    }
  )
}

# For an installed package, the spec that fetches the same version's source:
# from CRAN, Bioconductor, an r-universe or the GitHub commit it came from.
installed_origin <- function(desc) {
  pkg <- desc$Package
  ver <- desc$Version
  if (identical(desc$Priority, "base")) {
    return(NULL) # base packages are part of R, not on CRAN
  }
  if (identical(desc$RemoteType, "github") && !is.null(desc$RemoteRepo)) {
    return(list(
      source = "github", package = NA_character_, version = NULL,
      repo = paste(desc$RemoteUsername, desc$RemoteRepo, sep = "/"),
      ref = desc$RemoteSha %||% desc$RemoteRef %||% "HEAD",
      subdir = desc$RemoteSubdir %||% NA_character_, owner = NA_character_
    ))
  }
  repo <- desc$Repository %||% ""
  if (grepl("r-universe\\.dev", repo)) {
    owner <- sub("^https?://([^.]+)\\.r-universe\\.dev.*$", "\\1", repo)
    return(list(source = "universe", package = pkg, version = ver, owner = owner, ref = NULL))
  }
  if (!is.null(desc$biocViews) || grepl("Bioconductor", repo, ignore.case = TRUE)) {
    return(list(source = "bioc", package = pkg, version = ver, ref = NULL))
  }
  list(source = "cran", package = pkg, version = ver, ref = NULL)
}

source_url <- function(source, package, spec) {
  switch(source,
    github = sprintf("https://github.com/%s", spec$repo),
    bioc = sprintf("https://bioconductor.org/packages/%s", package),
    universe = sprintf("https://%s.r-universe.dev/%s", spec$owner, package),
    sprintf("https://CRAN.R-project.org/package=%s", package)
  )
}
