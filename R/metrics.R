# Dispatch links, reachability, tests and coverage.

# ---------------------------------------------------------------------------
# S3 and S4 dispatch
# ---------------------------------------------------------------------------

# Works out which definitions are S3 generics and methods, and links every
# method to the generic that dispatches to it. Returns a list keyed by
# definition name with kind, generic, class, dispatches (methods, for own
# generics), dispatched_by (own generic) and dispatched_from ("pkg::generic"
# for generics defined elsewhere, such as base::print).
link_dispatch <- function(defs, refs, ns_info, lookup) {
  nms <- names(defs)
  out <- lapply(defs, function(d) {
    list(
      kind = d$kind, generic = d$generic, class = d$class,
      dispatches = character(), dispatched_by = character(),
      dispatched_from = character()
    )
  })
  ext_generic <- function(g, pkg = NA_character_) {
    if (!is.na(pkg)) {
      return(paste0(pkg, "::", g))
    }
    if (g == "validity") {
      return("methods::validObject")
    }
    p <- lookup(g, any_base = TRUE)
    paste0(p %||% "?", "::", g)
  }

  # S3 generics: functions that call UseMethod()
  s3_generic <- character() # generic name -> definition name
  for (nm in nms) {
    um <- refs[[nm]]$usemethod
    if (length(um) && defs[[nm]]$kind == "function") {
      out[[nm]]$kind <- "s3_generic"
      s3_generic[um[1]] <- nm
    }
  }
  # S3 methods: registered in the NAMESPACE, or named generic.class for one of
  # the package's own generics
  s3 <- ns_info$s3
  # methods registered at run time, e.g. s3_register("vctrs::vec_cast", "x.y")
  for (r in unique(unlist(lapply(refs, `[[`, "s3_register")))) {
    parts <- strsplit(r, "|", fixed = TRUE)[[1]]
    gen <- parts[1]
    pkg <- if (grepl("::", gen, fixed = TRUE)) sub("::.*$", "", gen) else NA_character_
    gen <- sub("^.*::", "", gen)
    fun <- if (length(parts) >= 3L && nzchar(parts[3])) parts[3] else paste(gen, parts[2], sep = ".")
    s3 <- rbind(s3, data.frame(generic = gen, class = parts[2], fun = fun, pkg = pkg,
      stringsAsFactors = FALSE))
  }
  s3 <- s3[s3$fun %in% nms & !duplicated(s3$fun), , drop = FALSE]
  for (g in names(s3_generic)) {
    cand <- setdiff(nms[startsWith(nms, paste0(g, "."))], c(s3$fun, s3_generic))
    cand <- cand[vapply(defs[cand], function(d) d$kind == "function", NA)]
    if (length(cand)) {
      s3 <- rbind(s3, data.frame(
        generic = g, class = substring(cand, nchar(g) + 2L), fun = cand,
        pkg = NA_character_, stringsAsFactors = FALSE
      ))
    }
  }
  for (i in seq_len(nrow(s3))) {
    m <- s3$fun[i]
    g <- s3$generic[i]
    if (!(defs[[m]]$kind %in% c("function", "s3_generic"))) next
    if (out[[m]]$kind == "function") out[[m]]$kind <- "s3_method"
    out[[m]]$generic <- g
    out[[m]]$class <- s3$class[i]
    own_g <- unname(s3_generic[g])
    if (!is.na(own_g) && own_g != m) {
      out[[m]]$dispatched_by <- own_g
      out[[own_g]]$dispatches <- c(out[[own_g]]$dispatches, m)
    } else if (is.na(own_g)) {
      out[[m]]$dispatched_from <- ext_generic(g, s3$pkg[i])
    }
  }

  # S4: generics from setGeneric(), methods from setMethod()
  s4_generics <- nms[vapply(defs, function(d) d$kind == "s4_generic", NA)]
  for (m in nms[vapply(defs, function(d) d$kind == "s4_method", NA)]) {
    g <- defs[[m]]$generic
    if (g %in% s4_generics) {
      out[[m]]$dispatched_by <- g
      out[[g]]$dispatches <- c(out[[g]]$dispatches, m)
    } else {
      out[[m]]$dispatched_from <- ext_generic(g)
    }
  }
  out
}

# ---------------------------------------------------------------------------
# Reachability: which functions can be reached from the package's interface
# ---------------------------------------------------------------------------

hook_names <- c(".onLoad", ".onAttach", ".onUnload", ".onDetach", ".Last.lib", ".First.lib")

# Everything reachable from `roots` by calls, dispatch and R6 class use.
reach <- function(roots, calls, dispatches, r6_refs, r6) {
  # methods made available by using (or inheriting from) an R6 class
  class_members <- function(cls) {
    out <- character()
    seen <- character()
    while (!is.na(cls) && !is.null(r6[[cls]]) && !(cls %in% seen)) {
      ms <- c(r6[[cls]]$methods$public, r6[[cls]]$methods$active)
      out <- c(out, if (length(ms)) paste0(cls, "$", ms))
      seen <- c(seen, cls)
      cls <- r6[[cls]]$parent %||% NA_character_
    }
    out
  }
  seen <- character()
  todo <- unique(roots)
  while (length(todo)) {
    nm <- todo[1]
    todo <- todo[-1L]
    if (nm %in% seen) next
    seen <- c(seen, nm)
    nxt <- c(calls[[nm]], dispatches[[nm]], unlist(lapply(r6_refs[[nm]], class_members)))
    todo <- c(todo, setdiff(nxt, seen))
  }
  seen
}

# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------

test_files <- function(dir, package, installed) {
  roots <- if (installed) {
    c(system.file("tests", package = package), system.file("tinytest", package = package))
  } else {
    c(file.path(dir, "tests"), file.path(dir, "inst", "tinytest"))
  }
  roots <- roots[nzchar(roots) & dir.exists(roots)]
  unlist(lapply(roots, list.files,
    pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE
  ))
}

# Functions the tests refer to directly. Returns list(found = TRUE/FALSE,
# direct = names, r6_refs = classes used).
test_references <- function(files, resolve) {
  direct <- character()
  r6_refs <- character()
  for (f in files) {
    exprs <- tryCatch(parse(f, keep.source = FALSE, encoding = "UTF-8"), error = function(e) NULL)
    for (e in exprs) {
      res <- resolve(find_references(NULL, e))
      direct <- c(direct, res$internal)
      r6_refs <- c(r6_refs, res$r6_refs)
    }
  }
  list(found = length(files) > 0L, direct = unique(direct), r6_refs = unique(r6_refs))
}

# ---------------------------------------------------------------------------
# Coverage from covr
# ---------------------------------------------------------------------------

# Percentage of each function's expressions run by the tests, from a covr
# coverage object (covr::package_coverage()) or a data frame with columns
# `functions` and `value` (as.data.frame() of one; `filename` and
# `first_line` are used too when present).
#
# covr names functions its own way: R6 methods by their bare name ("add",
# for every class that has one) and S4 methods as "generic,Class-method". So
# when `defs` (with file, line and code) are given, each covr row is matched
# to the innermost definition whose lines contain it, and only rows that
# cannot be placed fall back to matching by name.
coverage_by_function <- function(coverage, defs = NULL) {
  if (is.null(coverage)) {
    return(NULL)
  }
  if (inherits(coverage, "coverage") && !is.data.frame(coverage) &&
    !requireNamespace("covr", quietly = TRUE)) {
    stop("Reading a covr coverage object needs the covr package.", call. = FALSE)
  }
  df <- if (is.data.frame(coverage)) coverage else as.data.frame(coverage)
  if (!all(c("functions", "value") %in% names(df))) {
    stop("`coverage` must be a covr coverage object or a data frame with ",
      "columns `functions` and `value`.",
      call. = FALSE
    )
  }
  owner <- rep(NA_character_, nrow(df))
  if (length(defs) && all(c("filename", "first_line") %in% names(df))) {
    span <- do.call(rbind, lapply(names(defs), function(nm) {
      d <- defs[[nm]]
      if (is.null(d$file) || is.na(d$file) || is.null(d$line) || is.na(d$line)) {
        return(NULL)
      }
      n <- length(strsplit(paste(d$code, collapse = "\n"), "\n", fixed = TRUE)[[1]])
      data.frame(name = nm, file = d$file, from = d$line, to = d$line + max(n, 1L) - 1L,
        stringsAsFactors = FALSE)
    }))
    if (!is.null(span)) {
      file <- basename(as.character(df$filename))
      for (i in seq_len(nrow(df))) {
        hit <- span[span$file == file[i] & span$from <= df$first_line[i] &
          span$to >= df$first_line[i], , drop = FALSE]
        if (nrow(hit)) owner[i] <- hit$name[which.min(hit$to - hit$from)]
      }
    }
  }
  # fall back to names: exact, S4 "-method" suffix, or a unique R6 method
  fn <- sub("-method$", "", as.character(df$functions))
  nms <- names(defs)
  for (i in which(is.na(owner) & !is.na(fn) & nzchar(fn))) {
    if (is.null(defs) || fn[i] %in% nms) {
      owner[i] <- fn[i]
    } else {
      r6 <- nms[endsWith(nms, paste0("$", fn[i]))]
      if (length(r6) == 1L) owner[i] <- r6
    }
  }
  keep <- !is.na(owner)
  if (!any(keep)) {
    return(structure(numeric(), names = character()))
  }
  pct <- tapply(df$value[keep] > 0, owner[keep], mean) * 100
  structure(as.numeric(round(pct, 1)), names = names(pct))
}
