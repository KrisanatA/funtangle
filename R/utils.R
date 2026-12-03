# Small helpers.

count_loc <- function(code) {
  lines <- unlist(strsplit(code, "\n", fixed = TRUE, useBytes = TRUE), use.names = FALSE)
  lines <- sub("^[[:space:]]+", "", lines, useBytes = TRUE)
  sum(nzchar(lines, keepNA = FALSE) & !grepl("^#", lines, useBytes = TRUE))
}

# Code and Rd text can carry bytes that are not valid UTF-8 (deparsing in a
# C locale, latin1 source files); repair them so regexes and JSON never fail.
clean_utf8 <- function(x) {
  if (!length(x)) {
    return(x)
  }
  x <- enc2utf8(as.character(x))
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) {
    fixed <- iconv(x[bad], "latin1", "UTF-8")
    fixed[is.na(fixed)] <- iconv(x[bad][is.na(fixed)], "UTF-8", "UTF-8", sub = "?")
    x[bad] <- fixed
  }
  x
}

format_args <- function(formals) {
  if (is.null(formals) || !length(formals)) {
    return("")
  }
  nms <- names(formals)
  vals <- vapply(seq_along(formals), function(i) {
    if (identical(formals[[i]], quote(expr = ))) {
      return(nms[i])
    }
    d <- paste(deparse(formals[[i]], width.cutoff = 60L), collapse = " ")
    if (nchar(d) > 40L) d <- paste0(substr(d, 1L, 37L), "...")
    paste0(nms[i], " = ", d)
  }, "")
  paste(vals, collapse = ", ")
}

read_description <- function(dir) {
  f <- file.path(dir, "DESCRIPTION")
  if (!file.exists(f)) stop("No DESCRIPTION file in ", dir, call. = FALSE)
  out <- as.list(read.dcf(f)[1, ])
  lapply(out, clean_utf8)
}

squish <- function(x) trimws(gsub("\\s+", " ", clean_utf8(x)))

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

.ft_cache <- new.env(parent = emptyenv())
.ft_cache$data <- list()
.ft_cache$misc <- list()
