# Resolving names to the package they come from.

default_pkgs <- c("base", "stats", "utils", "methods", "graphics", "grDevices", "datasets")

namespace_info <- function(package, dir) {
  ns_file <- file.path(dir, "NAMESPACE")
  info <- NULL
  if (file.exists(ns_file)) {
    # parseNamespaceFile() wants the directory to be named after the package
    tmp <- file.path(tempfile("ftns"), package)
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(dirname(tmp), recursive = TRUE), add = TRUE)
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
  # S3method(generic, class[, fun]) and delayed S3method(pkg::generic, class):
  # columns are generic, class, function name (NA = generic.class), package
  s3 <- data.frame(generic = character(), class = character(), fun = character(),
    pkg = character(), stringsAsFactors = FALSE)
  m <- info$S3methods
  if (length(m)) {
    s3 <- data.frame(
      generic = m[, 1], class = m[, 2],
      fun = ifelse(is.na(m[, 3]), paste(m[, 1], m[, 2], sep = "."), m[, 3]),
      pkg = if (ncol(m) >= 4L) m[, 4] else NA_character_,
      stringsAsFactors = FALSE
    )
  }
  list(
    exports = info$exports %||% character(),
    export_patterns = info$exportPatterns %||% character(),
    export_methods = info$exportMethods %||% character(),
    import_from = import_from,
    import_all = unique(import_all),
    s3 = s3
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

# Names a package exports. Installed packages are asked directly; otherwise,
# when `fetch` is TRUE, the package's source is downloaded from `repos` and its
# NAMESPACE read (exportPattern() is matched against the functions it defines).
package_exports <- function(p, fetch = FALSE, repos = cran_repos()) {
  key <- paste0("exports:", p)
  if (!is.null(.ft_cache$misc[[key]])) {
    return(.ft_cache$misc[[key]])
  }
  out <- if (p == "base") {
    ls(baseenv(), all.names = TRUE)
  } else if (nzchar(system.file(package = p))) {
    tryCatch(getNamespaceExports(p), error = function(e) character())
  } else if (fetch) {
    tryCatch(
      {
        dir <- fetch_repo_source(p, repos)$dir
        info <- namespace_info(p, dir)
        out <- info$exports
        if (length(info$export_patterns)) {
          defined <- names(collect_source_defs(dir)$defs)
          for (pat in info$export_patterns) out <- c(out, grep(pat, defined, value = TRUE))
        }
        unique(out)
      },
      error = function(e) NULL
    )
  }
  if (is.null(out)) {
    return(character()) # not cached: a later call may succeed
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

# Build a function that maps the references found in one definition to
# internal callees and external functions. `defs` are all definitions,
# `r6` the R6 class table (generator -> parent and method names).
make_resolver <- function(defs, package, ns_info, desc, include_base,
                          fetch_deps = FALSE, repos = cran_repos(), r6 = list()) {
  kinds <- vapply(defs, `[[`, "", "kind")
  own <- names(defs)[kinds %in% c("function", "s4_generic")] # callable by name
  declared <- declared_deps(desc)
  attached <- declared$package[declared$field == "Depends"]
  whole <- setdiff(unique(c(ns_info$import_all, attached)), c("R", package, default_pkgs))
  whole_exports <- lapply(whole, package_exports, fetch = fetch_deps, repos = repos)
  names(whole_exports) <- whole
  base_exports <- lapply(default_pkgs, package_exports)
  names(base_exports) <- default_pkgs
  generators <- names(r6)

  lookup <- function(nm, any_base = include_base) {
    if (nm %in% own) {
      return(package)
    }
    p <- ns_info$import_from[[nm]]
    if (!is.null(p)) {
      return(p)
    }
    for (p in whole) if (nm %in% whole_exports[[p]]) {
      return(p)
    }
    for (p in intersect(c(ns_info$import_all, attached), default_pkgs)) {
      if (nm %in% base_exports[[p]]) {
        return(p)
      }
    }
    if (any_base) {
      for (p in default_pkgs) if (nm %in% base_exports[[p]]) {
        return(p)
      }
    }
    NULL
  }

  # find an R6 method in a class or its ancestors
  r6_method <- function(cls, member, start_at_parent = FALSE) {
    if (start_at_parent) cls <- r6[[cls]]$parent %||% NA_character_
    seen <- character()
    while (!is.na(cls) && !is.null(r6[[cls]]) && !(cls %in% seen)) {
      if (member %in% unlist(r6[[cls]]$methods)) {
        return(paste0(cls, "$", member))
      }
      seen <- c(seen, cls)
      cls <- r6[[cls]]$parent %||% NA_character_
    }
    NULL
  }

  resolve <- function(refs, r6_class = NA_character_) {
    internal <- character()
    external <- list()
    r6_refs <- intersect(refs$symbols, generators)
    add_ext <- function(p, nm) {
      if (p == package) {
        if (nm %in% names(defs)) internal <<- c(internal, nm)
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
    for (nm in refs$calls) {
      p <- lookup(nm)
      if (!is.null(p)) add_ext(p, nm)
    }
    # bare symbols count when they name one of our own functions
    # (lapply(x, helper)) or an explicitly imported one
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
    # R6: self$m(), private$m(), super$m() and Gen$new()
    for (m in refs$members) {
      hit <- NULL
      if (grepl("^(self|private):", m) && !is.na(r6_class)) {
        hit <- r6_method(r6_class, sub("^[^:]*:", "", m))
      } else if (startsWith(m, "super:") && !is.na(r6_class)) {
        hit <- r6_method(r6_class, sub("^super:", "", m), start_at_parent = TRUE)
      } else if (grepl("$", m, fixed = TRUE)) {
        obj <- sub("\\$.*$", "", m)
        member <- sub("^[^$]*\\$", "", m)
        if (obj %in% generators) {
          r6_refs <- c(r6_refs, obj)
          hit <- r6_method(obj, if (member == "new") "initialize" else member)
        }
      }
      if (!is.null(hit)) internal <- c(internal, hit)
    }
    list(
      internal = unique(internal), external = unname(external),
      r6_refs = unique(r6_refs)
    )
  }

  list(resolve = resolve, lookup = lookup, own = own)
}
