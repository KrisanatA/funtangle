#' Analyse the function call graph of an R package
#'
#' Builds the data behind a [funtangle()] widget: every function defined by a
#' package, which of its own functions each one calls, which functions it uses
#' from other packages, and per-function metadata (documentation, lines of
#' code, arguments, source file and the source code itself).
#'
#' Code is *parsed*, never run, so packages that are not installed can be
#' analysed straight from their CRAN source tarball.
#'
#' @param package Name of the package to analyse.
#' @param source Where to read the code from.
#'   * `"auto"` (default): `"path"` if `path` is given, otherwise the installed
#'     copy if there is one, otherwise CRAN.
#'   * `"installed"`: the installed package (its namespace is loaded).
#'   * `"cran"`: download and unpack the source tarball from `repos`.
#'   * `"path"`: a package source directory given by `path` (handy for the
#'     package you are developing).
#' @param path Path to a package source directory, used when `source = "path"`.
#' @param include_base Include calls to functions in base R and the default
#'   packages (`stats`, `utils`, `methods`, ...) that the package does not
#'   explicitly import. Off by default because it swamps the graph.
#' @param include_code Include each function's source code in the result.
#' @param repos CRAN-like repository used when `source = "cran"`.
#' @param cache Re-use an earlier result for the same arguments in this R
#'   session.
#'
#' @return A list of class `funtangle_data` with elements `package`,
#'   `functions`, `docs` and `deps`.
#' @export
#' @examples
#' web <- funtangle_data("tools", include_code = FALSE)
#' head(names(web$functions))
funtangle_data <- function(package,
                           source = c("auto", "installed", "cran", "path"),
                           path = NULL,
                           include_base = FALSE,
                           include_code = TRUE,
                           repos = cran_repos(),
                           cache = TRUE) {
  source <- match.arg(source)
  if (!is.character(package) || length(package) != 1L || is.na(package)) {
    stop("`package` must be a single package name.", call. = FALSE)
  }
  if (source == "auto") {
    source <- if (!is.null(path)) {
      "path"
    } else if (nzchar(system.file(package = package))) {
      "installed"
    } else {
      "cran"
    }
  }

  key <- paste(package, source, path %||% "", include_base, include_code, sep = "|")
  if (cache && !is.null(.ft_cache$data[[key]])) {
    return(.ft_cache$data[[key]])
  }

  loc <- switch(source,
    installed = list(dir = find.package(package), installed = TRUE),
    cran = list(dir = fetch_cran_source(package, repos), installed = FALSE),
    path = {
      if (is.null(path) || !dir.exists(path)) {
        stop("`path` must be an existing package source directory.", call. = FALSE)
      }
      list(dir = normalizePath(path), installed = FALSE)
    }
  )

  desc <- read_description(loc$dir)
  if (!identical(desc$Package, package)) {
    stop(sprintf("Directory holds package '%s', not '%s'.", desc$Package, package),
      call. = FALSE
    )
  }

  defs <- if (loc$installed) {
    collect_installed_functions(package)
  } else {
    collect_source_functions(loc$dir)
  }

  ns_info <- namespace_info(package, loc$dir, loc$installed)
  resolver <- make_resolver(
    own = names(defs),
    package = package,
    ns_info = ns_info,
    desc = desc,
    include_base = include_base
  )

  docs <- collect_docs(package, loc$dir, loc$installed)

  fun_names <- names(defs)
  exported <- is_exported(fun_names, ns_info, loc$installed, package)
  s3 <- fun_names %in% ns_info$s3

  functions <- vector("list", length(defs))
  names(functions) <- fun_names
  ext_index <- list()
  for (i in seq_along(defs)) {
    d <- defs[[i]]
    refs <- find_references(d$formals, d$body)
    res <- resolver(refs)
    for (e in res$external) {
      ext_index[[e$package]][[e$name]] <- c(ext_index[[e$package]][[e$name]], fun_names[i])
    }
    functions[[i]] <- list(
      name = fun_names[i],
      exported = exported[i],
      s3 = s3[i],
      loc = count_loc(d$code),
      n_args = length(d$formals),
      args = format_args(d$formals),
      file = d$file,
      line = d$line,
      topic = docs$alias_map[[fun_names[i]]] %||% NA_character_,
      code = if (include_code) paste(d$code, collapse = "\n") else NA_character_,
      calls = sort(unique(res$internal)), # self-calls kept: recursion
      callers = character(),
      external = vapply(res$external, function(e) paste0(e$package, "::", e$name), "")
    )
  }
  for (nm in fun_names) {
    for (callee in functions[[nm]]$calls) {
      functions[[callee]]$callers <- c(functions[[callee]]$callers, nm)
    }
  }
  for (nm in fun_names) {
    functions[[nm]]$callers <- sort(unique(functions[[nm]]$callers))
  }

  declared <- declared_deps(desc)
  deps <- lapply(sort(names(ext_index)), function(p) {
    fns <- ext_index[[p]]
    list(
      package = p,
      field = declared$field[match(p, declared$package)] %||% NA_character_,
      functions = lapply(sort(names(fns)), function(f) {
        list(name = f, callers = sort(unique(fns[[f]])))
      })
    )
  })

  total_loc <- sum(vapply(functions, function(f) f$loc, 0))
  n_edges <- sum(vapply(functions, function(f) length(f$calls), 0))

  out <- structure(
    list(
      package = list(
        name = package,
        version = desc$Version %||% NA_character_,
        title = squish(desc$Title %||% ""),
        description = squish(desc$Description %||% ""),
        source = source,
        url = sprintf("https://CRAN.R-project.org/package=%s", package),
        depends = declared$package[declared$field == "Depends"],
        imports = declared$package[declared$field == "Imports"],
        linking_to = declared$package[declared$field == "LinkingTo"],
        suggests = declared$package[declared$field == "Suggests"],
        n_functions = length(functions),
        n_exported = sum(exported),
        total_loc = total_loc,
        n_edges = n_edges
      ),
      functions = functions,
      docs = docs$topics,
      deps = deps
    ),
    class = "funtangle_data"
  )

  if (cache) .ft_cache$data[[key]] <- out
  out
}

#' @export
print.funtangle_data <- function(x, ...) {
  p <- x$package
  cat(sprintf("<funtangle_data> %s %s (%s)\n", p$name, p$version, p$source))
  cat(sprintf(
    "  %d functions (%d exported), %d lines of code, %d internal calls\n",
    p$n_functions, p$n_exported, p$total_loc, p$n_edges
  ))
  if (length(x$deps)) {
    used <- vapply(x$deps, function(d) {
      sprintf("%s (%d)", d$package, length(d$functions))
    }, "")
    cat("  uses:", paste(used, collapse = ", "), "\n")
  }
  invisible(x)
}

#' @export
as.data.frame.funtangle_data <- function(x, ...) {
  f <- x$functions
  data.frame(
    name = names(f),
    exported = vapply(f, `[[`, NA, "exported"),
    loc = vapply(f, `[[`, 0, "loc"),
    n_args = vapply(f, `[[`, 0L, "n_args"),
    n_calls = vapply(f, function(z) length(z$calls), 0L),
    n_callers = vapply(f, function(z) length(z$callers), 0L),
    n_external = vapply(f, function(z) length(z$external), 0L),
    file = vapply(f, function(z) z$file %||% NA_character_, ""),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# Collecting function definitions
# ---------------------------------------------------------------------------

collect_installed_functions <- function(package) {
  ns <- asNamespace(package)
  nms <- sort(ls(ns, all.names = TRUE))
  out <- list()
  for (nm in nms) {
    f <- get0(nm, envir = ns, inherits = FALSE)
    if (!is.function(f) || is.primitive(f)) next
    sr <- utils::getSrcref(f)
    code <- clean_utf8(if (!is.null(sr)) as.character(sr) else deparse(f, width.cutoff = 80L))
    out[[nm]] <- list(
      formals = formals(f),
      body = body(f),
      code = code,
      file = if (!is.null(sr)) basename(utils::getSrcFilename(f)) else NA_character_,
      line = if (!is.null(sr)) utils::getSrcLocation(f, "line") else NA_integer_
    )
  }
  out
}

collect_source_functions <- function(dir) {
  files <- r_files(dir)
  out <- list()
  for (file in files) {
    exprs <- tryCatch(
      parse(file, keep.source = TRUE, encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(exprs)) next
    srcrefs <- attr(exprs, "srcref")
    for (i in seq_along(exprs)) {
      for (def in function_assignments(exprs[[i]])) {
        sr <- srcrefs[[i]]
        out[[def$name]] <- list(
          formals = def$fun[[2]],
          body = def$fun[[3]],
          code = clean_utf8(as.character(sr)),
          file = basename(file),
          line = as.integer(sr[[1]])
        )
      }
    }
  }
  out
}

# R files in collation order, as R CMD INSTALL would see them (mostly).
r_files <- function(dir) {
  rdir <- file.path(dir, "R")
  all <- list.files(rdir, pattern = "\\.[RrSsq]$", full.names = TRUE)
  unix <- file.path(rdir, "unix")
  if (dir.exists(unix)) {
    all <- c(all, list.files(unix, pattern = "\\.[RrSsq]$", full.names = TRUE))
  }
  collate <- read_description(dir)$Collate
  if (!is.null(collate)) {
    ord <- scan(text = collate, what = "", quiet = TRUE)
    ordered <- file.path(rdir, ord)
    all <- c(ordered[file.exists(ordered)], setdiff(all, ordered))
  }
  all
}

# Find `name <- function(...) ...` (and `=`, `<<-`, chained `a <- b <- function`)
function_assignments <- function(expr) {
  out <- list()
  names <- character()
  while (is.call(expr) && length(expr) == 3L &&
    (identical(expr[[1]], as.name("<-")) || identical(expr[[1]], as.name("=")) ||
      identical(expr[[1]], as.name("<<-")))) {
    lhs <- expr[[2]]
    if (is.symbol(lhs) || is.character(lhs)) names <- c(names, as.character(lhs))
    expr <- expr[[3]]
  }
  if (length(names) && is_function_expr(expr)) {
    for (nm in names) out[[length(out) + 1L]] <- list(name = nm, fun = expr)
  }
  out
}

is_function_expr <- function(x) {
  is.call(x) && (identical(x[[1]], as.name("function")) || identical(x[[1]], as.name("\\")))
}

# ---------------------------------------------------------------------------
# Walking code
# ---------------------------------------------------------------------------

# Returns list(calls = <symbols in call position>, symbols = <other symbols>,
# qualified = data.frame(package, name) for pkg::fun).
find_references <- function(formals, body) {
  env <- new.env(parent = emptyenv())
  env$calls <- character()
  env$symbols <- character()
  env$qualified <- character()
  env$locals <- names(formals) %||% character()

  is_missing <- function(x) identical(x, quote(expr = ))

  walk <- function(x) {
    if (is_missing(x)) {
      return(invisible())
    }
    if (is.symbol(x)) {
      nm <- as.character(x)
      if (nzchar(nm)) env$symbols <- c(env$symbols, nm)
      return(invisible())
    }
    if (is.pairlist(x)) {
      for (i in seq_along(x)) if (!is_missing(x[[i]])) walk(x[[i]])
      return(invisible())
    }
    if (!is.call(x)) {
      return(invisible())
    }
    head <- x[[1]]
    if (is.symbol(head)) {
      fn <- as.character(head)
      if (fn %in% c("::", ":::") && length(x) == 3L) {
        env$qualified <- c(env$qualified, paste0(as.character(x[[2]]), "::", as.character(x[[3]])))
        return(invisible())
      }
      if (fn %in% c("quote", "~", "bquote")) {
        return(invisible())
      }
      if (fn %in% c("$", "@") && length(x) == 3L) {
        walk(x[[2]])
        return(invisible())
      }
      if (fn %in% c("<-", "=", "<<-") && length(x) == 3L && is.symbol(x[[2]])) {
        env$locals <- c(env$locals, as.character(x[[2]]))
      }
      if (fn == "function") {
        env$locals <- c(env$locals, names(x[[2]]))
        if (!is.null(x[[2]])) walk(x[[2]])
        walk(x[[3]])
        return(invisible())
      }
      if (fn %in% c("do.call", "match.fun", "Recall") && length(x) >= 2L &&
        is.character(x[[2]]) && length(x[[2]]) == 1L) {
        env$calls <- c(env$calls, x[[2]])
      }
      env$calls <- c(env$calls, fn)
    } else {
      walk(head)
    }
    args <- as.list(x)[-1L]
    for (i in seq_along(args)) {
      if (!is_missing(args[[i]])) walk(args[[i]])
    }
    invisible()
  }

  if (!is.null(formals)) walk(as.pairlist(formals))
  walk(body)
  list(
    calls = setdiff(unique(env$calls)[is_function_name(unique(env$calls))], r_syntax),
    symbols = setdiff(unique(env$symbols), env$locals),
    qualified = unique(env$qualified)
  )
}

# Language constructs that are technically calls but not worth drawing.
r_syntax <- c(
  "if", "for", "while", "repeat", "break", "next", "function", "return",
  "invisible", "missing", "on.exit", "stop", "warning", "UseMethod", "NextMethod",
  "standardGeneric"
)

# Ordinary names and %op% operators; not `{`, `<-`, `[`, `+` and friends.
is_function_name <- function(x) {
  grepl("^([[:alpha:]]|[.][[:alpha:]._]|[.]$)[[:alnum:]._]*$", x) | grepl("^%.*%$", x)
}

# ---------------------------------------------------------------------------
# Resolving names to packages
# ---------------------------------------------------------------------------

namespace_info <- function(package, dir, installed) {
  ns_file <- file.path(dir, "NAMESPACE")
  info <- if (file.exists(ns_file)) {
    tryCatch(parseNamespaceFile(basename(dir), dirname(dir)), error = function(e) NULL)
  }
  # parseNamespaceFile needs the directory to be named after the package
  if (is.null(info) && file.exists(ns_file)) {
    tmp <- file.path(tempfile("ftns"), package)
    dir.create(tmp, recursive = TRUE)
    file.copy(ns_file, tmp)
    info <- tryCatch(parseNamespaceFile(package, dirname(tmp)), error = function(e) NULL)
  }
  info <- info %||% list()

  import_from <- list() # function name -> package
  import_all <- character() # whole packages imported
  for (imp in info$imports) {
    if (is.character(imp)) {
      import_all <- c(import_all, imp[[1]])
    } else if (is.list(imp) && length(imp) >= 2L) {
      fns <- imp[[2]]
      if (!is.null(names(fns)) && any(nzchar(names(fns)))) {
        fns <- ifelse(nzchar(names(fns)), names(fns), fns)
      }
      for (f in fns) import_from[[f]] <- imp[[1]]
    }
  }
  s3 <- character()
  if (length(info$S3methods)) {
    m <- info$S3methods
    s3 <- ifelse(is.na(m[, 4]), paste(m[, 1], m[, 2], sep = "."), m[, 4])
    s3 <- c(s3, m[, 3][!is.na(m[, 3])])
  }
  list(
    exports = info$exports %||% character(),
    export_patterns = info$exportPatterns %||% character(),
    import_from = import_from,
    import_all = unique(import_all),
    s3 = unique(s3)
  )
}

is_exported <- function(fun_names, ns_info, installed, package) {
  if (installed) {
    exports <- tryCatch(getNamespaceExports(package), error = function(e) character())
    return(fun_names %in% exports)
  }
  out <- fun_names %in% ns_info$exports
  for (p in ns_info$export_patterns) out <- out | grepl(p, fun_names)
  out
}

default_pkgs <- c("base", "stats", "utils", "methods", "graphics", "grDevices", "datasets")

make_resolver <- function(own, package, ns_info, desc, include_base) {
  declared <- declared_deps(desc)
  attached <- declared$package[declared$field == "Depends"]
  whole <- unique(c(ns_info$import_all, attached))
  whole <- setdiff(whole, c("R", package))
  whole_exports <- lapply(whole, package_exports)
  names(whole_exports) <- whole
  base_exports <- lapply(default_pkgs, package_exports)
  names(base_exports) <- default_pkgs

  lookup <- function(nm) {
    if (nm %in% own) {
      return(list(package = package))
    }
    p <- ns_info$import_from[[nm]]
    if (!is.null(p)) {
      return(list(package = p))
    }
    for (p in whole) if (nm %in% whole_exports[[p]]) {
      return(list(package = p))
    }
    if (include_base) {
      for (p in default_pkgs) if (nm %in% base_exports[[p]]) {
        return(list(package = p))
      }
    }
    NULL
  }

  function(refs) {
    internal <- character()
    external <- list()
    add_ext <- function(p, nm) {
      if (p == package) {
        if (nm %in% own) internal <<- c(internal, nm)
        return(invisible())
      }
      if (!include_base && p %in% default_pkgs && !(p %in% declared$package)) {
        return(invisible())
      }
      if (!include_base && p == "base") {
        return(invisible())
      }
      external[[paste0(p, "::", nm)]] <<- list(package = p, name = nm)
    }
    # calls: anything that resolves
    for (nm in refs$calls) {
      hit <- lookup(nm)
      if (is.null(hit)) next
      add_ext(hit$package, nm)
    }
    # bare symbols: only treat as a function reference if it is one of our own
    # functions (e.g. lapply(x, helper)) or an explicitly imported function
    for (nm in refs$symbols) {
      if (nm %in% own) {
        internal <- c(internal, nm)
      } else if (!is.null(ns_info$import_from[[nm]])) {
        add_ext(ns_info$import_from[[nm]], nm)
      }
    }
    for (q in refs$qualified) {
      parts <- strsplit(q, "::", fixed = TRUE)[[1]]
      add_ext(parts[1], parts[2])
    }
    list(internal = unique(internal), external = unname(external))
  }
}

package_exports <- function(p) {
  key <- paste0("exports:", p)
  if (!is.null(.ft_cache$misc[[key]])) {
    return(.ft_cache$misc[[key]])
  }
  out <- if (p == "base") {
    ls(baseenv(), all.names = TRUE)
  } else if (nzchar(system.file(package = p))) {
    tryCatch(getNamespaceExports(p), error = function(e) character())
  } else {
    character()
  }
  .ft_cache$misc[[key]] <- out
  out
}

declared_deps <- function(desc) {
  fields <- c("Depends", "Imports", "LinkingTo", "Suggests")
  pkg <- character()
  field <- character()
  for (f in fields) {
    v <- desc[[f]]
    if (is.null(v)) next
    parts <- trimws(strsplit(v, ",", fixed = TRUE)[[1]])
    parts <- trimws(sub("\\(.*$", "", parts))
    parts <- parts[nzchar(parts) & parts != "R"]
    pkg <- c(pkg, parts)
    field <- c(field, rep(f, length(parts)))
  }
  data.frame(package = pkg, field = field, stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------------------
# Documentation
# ---------------------------------------------------------------------------

collect_docs <- function(package, dir, installed) {
  db <- tryCatch(
    if (installed) tools::Rd_db(package) else tools::Rd_db(dir = dir),
    error = function(e) list()
  )
  topics <- list()
  alias_map <- list()
  for (file in names(db)) {
    rd <- db[[file]]
    topic <- sub("\\.Rd$", "", basename(file))
    tags <- vapply(rd, function(x) attr(x, "Rd_tag") %||% "", "")
    get_section <- function(tag) {
      i <- which(tags == tag)
      if (length(i)) rd[[i[1]]] else NULL
    }
    aliases <- vapply(rd[tags == "\\alias"], function(x) squish(rd_text(x)), "")
    args <- list()
    arg_sec <- get_section("\\arguments")
    if (!is.null(arg_sec)) {
      for (item in arg_sec) {
        if (identical(attr(item, "Rd_tag"), "\\item") && length(item) >= 2L) {
          args[[length(args) + 1L]] <- list(
            name = squish(rd_text(item[[1]])),
            text = rd_paragraphs(item[[2]])
          )
        }
      }
    }
    topics[[topic]] <- list(
      topic = topic,
      title = squish(rd_text(get_section("\\title"))),
      description = rd_paragraphs(get_section("\\description")),
      usage = trimws(rd_text(get_section("\\usage"), code = FALSE)),
      arguments = args,
      value = rd_paragraphs(get_section("\\value"))
    )
    for (a in aliases) if (is.null(alias_map[[a]])) alias_map[[a]] <- topic
  }
  list(topics = topics, alias_map = alias_map)
}

# Flatten an Rd fragment to text; inline code is wrapped in backticks.
rd_text <- function(x, code = TRUE) {
  if (is.null(x)) {
    return("")
  }
  tag <- attr(x, "Rd_tag") %||% ""
  if (tag %in% c("COMMENT", "\\Sexpr", "\\figure", "\\out", "\\if", "\\ifelse")) {
    return("")
  }
  if (tag %in% c("\\dots", "\\ldots")) {
    return("...")
  }
  if (tag == "\\R") {
    return("R")
  }
  if (tag == "\\cr") {
    return("\n")
  }
  if (is.character(x)) {
    return(paste(clean_utf8(x), collapse = ""))
  }
  inner <- paste(vapply(x, rd_text, "", code = code), collapse = "")
  if (tag == "\\href" && length(x) >= 2L) {
    return(rd_text(x[[2]], code = code))
  }
  if (code && tag %in% c("\\code", "\\verb", "\\pkg", "\\env", "\\option", "\\file", "\\samp", "\\var")) {
    return(paste0("`", gsub("`", "", inner), "`"))
  }
  if (tag == "\\dQuote") {
    return(paste0("\u201c", inner, "\u201d"))
  }
  if (tag == "\\sQuote") {
    return(paste0("\u2018", inner, "\u2019"))
  }
  if (tag == "\\item") {
    return(paste0("\n\u2022 ", inner))
  }
  if (tag %in% c("\\itemize", "\\enumerate", "\\describe")) {
    return(paste0("\n", inner, "\n\n"))
  }
  inner
}

rd_paragraphs <- function(x) {
  txt <- rd_text(x)
  if (!nzchar(trimws(txt))) {
    return(character())
  }
  paras <- strsplit(txt, "\n[ \t]*\n+")[[1]]
  paras <- vapply(paras, function(p) {
    lines <- strsplit(p, "\n", fixed = TRUE)[[1]]
    lines <- gsub("[ \t]+", " ", trimws(lines))
    lines <- lines[nzchar(lines)]
    # re-flow wrapped source lines; keep breaks only before list bullets
    sep <- ifelse(startsWith(lines[-1L], "\u2022"), "\n", " ")
    paste0(lines, c(sep, ""), collapse = "")
  }, "", USE.NAMES = FALSE)
  paras[nzchar(paras)]
}

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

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
