#' Analyse the function call graph of an R package
#'
#' Builds the data behind a [funtangle()] widget: every function a package
#' defines, which of its own functions each one calls (including S3/S4
#' dispatch and R6 method calls), which functions it uses from other packages,
#' and per-function metadata: documentation, lines of code, cyclomatic
#' complexity, fan-in and fan-out, whether it is reachable from the exported
#' interface, and whether the tests refer to it.
#'
#' Code is *parsed*, never run, so packages that are not installed can be
#' analysed straight from their source.
#'
#' @section What counts as a function:
#' Top-level `name <- function()` definitions (also `=`, chains and
#' `assign("name", function() ...)`); functions made by factories
#' (`name <- some_factory(...)`, where the factory is one of the package's own
#' functions that returns a function, a known one such as `Vectorize()` or
#' `purrr::partial()`, or any call given a function literal); S4 generics and
#' methods (`setGeneric()`, `setMethod()`, `setReplaceMethod()`,
#' `setValidity()`), shown as `generic,Class`; and R6 methods, shown as
#' `Class$method`, with `self$`, `private$`, `super$` and `Class$new()` calls
#' resolved.
#'
#' @section Where the code comes from:
#' `package` can be a plain name or a spec:
#'
#' | Spec | Source |
#' |---|---|
#' | `"dplyr"` | the installed copy, else CRAN |
#' | `"dplyr@1.0.0"`, `"cran::dplyr@1.0.0"` | that CRAN version (archived versions too) |
#' | `"bioc::Biobase"` | Bioconductor ([bioc_repos()]) |
#' | `"universe::r-lib/cli"` | an r-universe (owner/package) |
#' | `"r-lib/cli"`, `"github::r-lib/cli@v3.6.0"`, `"owner/repo/subdir@ref"` | GitHub |
#'
#' @param package Package name, or a spec (see *Where the code comes from*).
#' @param source Where to read the code from. `"auto"` (default) follows the
#'   spec in `package`; for a plain name it uses `path` if given, then the
#'   installed copy, then CRAN. The others force one source: `"installed"`,
#'   `"cran"`, `"bioc"`, `"universe"`, `"github"` or `"path"`.
#' @param path Path to a package source directory, for `source = "path"`.
#' @param version Package version to fetch from a CRAN-like repository; older
#'   versions come from the repository's archive.
#' @param ref GitHub branch, tag or commit (default `"HEAD"`).
#' @param prefer_source For an installed package, analyse the source of the
#'   same version instead (from CRAN, Bioconductor, its r-universe or the
#'   GitHub commit it was installed from). Gives exact lines of code, files and
#'   line numbers, and finds things only visible in source such as top-level
#'   code. Falls back to the installed copy when the source cannot be fetched
#'   (for example base packages, which are part of R).
#' @param include_base Include calls to functions in base R and the default
#'   packages (`stats`, `utils`, `methods`, ...) that the package does not
#'   explicitly import. Off by default because it swamps the graph.
#' @param include_code Include each function's source code in the result.
#' @param fetch_deps For dependencies imported whole with `import()` (or
#'   listed in `Depends`) that are not installed, download their source from
#'   `repos` to learn what they export, so calls into them are recognised.
#' @param tests Look for the package's tests (`tests/`, `inst/tinytest/`) and
#'   record which functions they refer to, directly or through other
#'   functions. Static: nothing is run.
#' @param coverage Optional line coverage from covr: the result of
#'   `covr::package_coverage()` (or a data frame with columns `functions` and
#'   `value`). funtangle never runs tests itself; run covr yourself and pass
#'   the result to colour functions by coverage.
#' @param repos CRAN-like repository for CRAN downloads and `fetch_deps`.
#' @param cache Re-use an earlier result for the same arguments in this R
#'   session.
#'
#' @return A list of class `funtangle_data` with elements `package`,
#'   `functions`, `docs` and `deps`.
#' @export
#' @examples
#' web <- funtangle_data("tools", include_code = FALSE)
#' head(as.data.frame(web))
#' \dontrun{
#' funtangle_data("dplyr@1.0.0")          # an archived CRAN release
#' funtangle_data("r-lib/cli")            # GitHub
#' funtangle_data("bioc::Biobase")        # Bioconductor
#' funtangle_data("glue", prefer_source = TRUE)
#' }
funtangle_data <- function(package,
                           source = c("auto", "installed", "cran", "bioc", "universe", "github", "path"),
                           path = NULL,
                           version = NULL,
                           ref = NULL,
                           prefer_source = getOption("funtangle.prefer_source", FALSE),
                           include_base = FALSE,
                           include_code = TRUE,
                           fetch_deps = getOption("funtangle.fetch_deps", TRUE),
                           tests = TRUE,
                           coverage = NULL,
                           repos = cran_repos(),
                           cache = TRUE) {
  source <- match.arg(source)
  if (!is.character(package) || length(package) != 1L || is.na(package) || !nzchar(package)) {
    stop("`package` must be a single package name.", call. = FALSE)
  }

  key <- paste(package, source, path %||% "", version %||% "", ref %||% "", prefer_source,
    include_base, include_code, fetch_deps, tests,
    sep = "|"
  )
  use_cache <- cache && is.null(coverage)
  if (use_cache && !is.null(.ft_cache$data[[key]])) {
    return(.ft_cache$data[[key]])
  }

  loc <- locate_package(package, source, path, version, ref, prefer_source, repos)
  desc <- read_description(loc$dir)
  pkg <- desc$Package
  if (!is.na(loc$spec$package) && !identical(pkg, loc$spec$package)) {
    stop(sprintf("Found package '%s', not '%s'.", pkg, loc$spec$package), call. = FALSE)
  }

  collected <- if (loc$installed) collect_installed_defs(pkg) else collect_source_defs(loc$dir)
  defs <- collected$defs
  r6 <- collected$r6
  ns_info <- namespace_info(pkg, loc$dir)
  resolver <- make_resolver(defs, pkg, ns_info, desc, include_base,
    fetch_deps = fetch_deps, repos = repos, r6 = r6
  )
  docs <- collect_docs(pkg, loc$dir, loc$installed)
  nms <- names(defs)

  # references and calls
  refs <- lapply(defs, function(d) find_references(d$formals, d$body))
  res <- lapply(nms, function(nm) resolver$resolve(refs[[nm]], defs[[nm]]$r6_class))
  names(res) <- nms
  calls <- lapply(res, function(r) sort(r$internal))
  callers <- lapply(nms, function(nm) sort(nms[vapply(calls, function(cl) nm %in% cl, NA)]))
  names(callers) <- nms

  dispatch <- link_dispatch(defs, refs, ns_info, resolver$lookup)
  dispatches <- lapply(dispatch, `[[`, "dispatches")
  kinds <- vapply(dispatch, `[[`, "", "kind")

  # exported interface
  plain <- kinds %in% c("function", "s3_generic", "s3_method", "s4_generic")
  exported <- rep(FALSE, length(nms))
  exported[plain] <- is_exported(nms[plain], ns_info, loc$installed, pkg)
  # exportMethods(g) exports the generic g as well
  exported[kinds == "s4_generic" & nms %in% ns_info$export_methods] <- TRUE
  gen_exported <- is_exported(names(r6), ns_info, loc$installed, pkg)
  names(gen_exported) <- names(r6)
  for (i in which(kinds == "r6_method")) {
    d <- defs[[i]]
    exported[i] <- isTRUE(gen_exported[d$r6_class]) && d$visibility != "private"
  }
  for (i in which(kinds == "s4_method")) {
    g <- defs[[i]]$generic
    exported[i] <- g %in% ns_info$export_methods || g %in% nms[exported]
  }

  # reachability from the interface
  toplevel <- unlist(lapply(collected$toplevel, function(e) {
    r <- resolver$resolve(find_references(NULL, e))
    c(r$internal, unlist(lapply(r$r6_refs, function(cls) paste0(cls, "$initialize"))))
  }))
  ext_dispatched <- nms[vapply(dispatch, function(x) length(x$dispatched_from) > 0L, NA)]
  r6_roots <- names(gen_exported)[gen_exported]
  roots <- c(nms[exported], intersect(nms, hook_names), ext_dispatched, toplevel)
  r6_refs <- lapply(res, `[[`, "r6_refs")
  r6_refs <- mapply(function(r, d) unique(c(r, if (!is.na(d$r6_class)) d$r6_class)),
    r6_refs, defs,
    SIMPLIFY = FALSE
  )
  root_refs <- list(.root = r6_roots)
  reachable <- reach(c(".root", roots), c(calls, list(.root = character())),
    dispatches, c(r6_refs, root_refs), r6
  )

  # tests
  tested <- rep(NA_character_, length(nms))
  n_test_files <- 0L
  if (isTRUE(tests)) {
    files <- test_files(loc$dir, pkg, loc$installed)
    n_test_files <- length(files)
    if (n_test_files) {
      tr <- test_references(files, function(r) resolver$resolve(r))
      via <- reach(c(".tests", tr$direct), c(calls, list(.tests = character())),
        dispatches, c(r6_refs, list(.tests = tr$r6_refs)), r6
      )
      tested <- ifelse(nms %in% tr$direct, "direct", ifelse(nms %in% via, "indirect", "none"))
    }
  }
  cov <- coverage_by_function(coverage, defs)

  # assemble
  ext_index <- list()
  functions <- vector("list", length(nms))
  names(functions) <- nms
  for (i in seq_along(nms)) {
    nm <- nms[i]
    d <- defs[[nm]]
    dp <- dispatch[[nm]]
    for (e in res[[nm]]$external) {
      ext_index[[e$package]][[e$name]] <- c(ext_index[[e$package]][[e$name]], nm)
    }
    external <- vapply(res[[nm]]$external, function(e) paste0(e$package, "::", e$name), "")
    topic <- docs$alias_map[[nm]] %||%
      (if (!is.na(d$r6_class)) docs$alias_map[[d$r6_class]]) %||% NA_character_
    functions[[i]] <- list(
      name = nm,
      kind = dp$kind,
      defined_by = d$defined_by,
      exported = exported[i],
      s3 = dp$kind == "s3_method",
      generic = dp$generic,
      class = dp$class,
      r6_class = d$r6_class,
      visibility = d$visibility,
      created_by = d$created_by,
      loc = count_loc(d$code),
      complexity = refs[[nm]]$complexity,
      n_args = length(d$formals),
      args = format_args(d$formals),
      file = d$file,
      line = d$line,
      topic = topic,
      code = if (include_code) paste(d$code, collapse = "\n") else NA_character_,
      calls = calls[[nm]], # self-calls kept: recursion
      calls_n = as.integer(res[[nm]]$internal_n[calls[[nm]]]), # call sites, matching `calls`
      callers = callers[[nm]],
      external = external,
      external_n = vapply(res[[nm]]$external, function(e) as.integer(e$n), 0L),
      dispatches = sort(dp$dispatches),
      dispatched_by = dp$dispatched_by,
      dispatched_from = dp$dispatched_from,
      fan_in = length(unique(c(setdiff(callers[[nm]], nm), dp$dispatched_by))),
      fan_out = length(setdiff(calls[[nm]], nm)) + length(external),
      unused = !(nm %in% reachable),
      tested = tested[i],
      coverage = if (!is.null(cov) && nm %in% names(cov)) cov[[nm]] else NA_real_
    )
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

  num <- function(field) vapply(functions, function(f) as.numeric(f[[field]]), 0)
  cov_all <- if (!is.null(coverage)) {
    df <- if (is.data.frame(coverage)) coverage else as.data.frame(coverage) # covr loaded above
    round(mean(df$value > 0) * 100, 1)
  } else {
    NA_real_
  }
  out <- structure(
    list(
      package = list(
        name = pkg,
        version = desc$Version %||% NA_character_,
        title = squish(desc$Title %||% ""),
        description = squish(desc$Description %||% ""),
        source = loc$source,
        source_detail = loc$detail,
        url = source_url(loc$source, pkg, loc$spec),
        depends = declared$package[declared$field == "Depends"],
        imports = declared$package[declared$field == "Imports"],
        linking_to = declared$package[declared$field == "LinkingTo"],
        suggests = declared$package[declared$field == "Suggests"],
        n_functions = length(functions),
        n_exported = sum(exported),
        total_loc = sum(num("loc")),
        n_edges = sum(lengths(calls)),
        n_dispatch = sum(lengths(dispatches)),
        n_unused = sum(vapply(functions, `[[`, NA, "unused")),
        mean_complexity = if (length(functions)) round(mean(num("complexity")), 1) else NA_real_,
        n_test_files = n_test_files,
        n_tested = sum(tested %in% c("direct", "indirect")),
        coverage = cov_all,
        kinds = as.list(table(factor(kinds, levels = c(
          "function", "s3_generic", "s3_method", "s4_generic", "s4_method", "r6_method"
        ))))
      ),
      functions = functions,
      docs = docs$topics,
      deps = deps
    ),
    class = "funtangle_data"
  )

  if (use_cache) .ft_cache$data[[key]] <- out
  out
}

# Decide where the code comes from and get a directory holding it.
locate_package <- function(package, source, path, version, ref, prefer_source, repos) {
  spec <- parse_spec(package, source, version, ref)
  if (spec$source == "auto") {
    spec$source <- if (!is.null(path)) {
      "path"
    } else if (nzchar(system.file(package = spec$package))) {
      "installed"
    } else {
      "cran"
    }
  }
  if (spec$source == "path") {
    if (is.null(path) || !dir.exists(path)) {
      stop("`path` must be an existing package source directory.", call. = FALSE)
    }
    return(list(dir = normalizePath(path), installed = FALSE, source = "path",
      detail = "local source", spec = spec))
  }
  if (spec$source == "installed") {
    dir <- find.package(spec$package)
    if (isTRUE(prefer_source)) {
      origin <- installed_origin(read_description(dir))
      got <- if (!is.null(origin)) tryCatch(fetch_source(origin, repos), error = function(e) NULL)
      if (!is.null(got)) {
        origin$package <- spec$package
        return(list(dir = got$dir, installed = FALSE, source = origin$source,
          detail = paste(got$detail, "(source of the installed version)"), spec = origin))
      }
    }
    return(list(dir = dir, installed = TRUE, source = "installed",
      detail = "installed", spec = spec))
  }
  got <- fetch_source(spec, repos)
  list(dir = got$dir, installed = FALSE, source = spec$source, detail = got$detail, spec = spec)
}

#' @export
print.funtangle_data <- function(x, ...) {
  p <- x$package
  cat(sprintf("<funtangle_data> %s %s (%s)\n", p$name, p$version, p$source_detail %||% p$source))
  cat(sprintf(
    "  %d functions (%d exported), %d lines of code, %d internal calls\n",
    p$n_functions, p$n_exported, p$total_loc, p$n_edges
  ))
  k <- unlist(p$kinds)
  k <- k[names(k) != "function" & k > 0]
  if (length(k)) {
    label <- c(
      s3_generic = "S3 generic", s3_method = "S3 method", s4_generic = "S4 generic",
      s4_method = "S4 method", r6_method = "R6 method"
    )[names(k)]
    label <- ifelse(k == 1L, label, paste0(label, "s"))
    cat("  ", paste(sprintf("%d %s", k, label), collapse = ", "), "\n", sep = "")
  }
  extra <- c(
    if (isTRUE(p$n_unused > 0)) sprintf("%d unused", p$n_unused),
    if (isTRUE(p$n_test_files > 0)) sprintf("%d of %d tested", p$n_tested, p$n_functions),
    if (!is.na(p$coverage %||% NA)) sprintf("%.1f%% line coverage", p$coverage),
    if (!is.na(p$mean_complexity %||% NA)) sprintf("mean complexity %.1f", p$mean_complexity)
  )
  if (length(extra)) cat("  ", paste(extra, collapse = ", "), "\n", sep = "")
  if (length(x$deps)) {
    used <- vapply(x$deps, function(d) sprintf("%s (%d)", d$package, length(d$functions)), "")
    cat("  uses:", paste(used, collapse = ", "), "\n")
  }
  invisible(x)
}

#' @export
as.data.frame.funtangle_data <- function(x, ...) {
  f <- x$functions
  col <- function(field, type) vapply(f, function(z) z[[field]] %||% type[NA], type)
  data.frame(
    name = names(f),
    kind = col("kind", ""),
    exported = col("exported", NA),
    loc = vapply(f, function(z) as.numeric(z$loc), 0),
    complexity = vapply(f, function(z) as.numeric(z$complexity), 0),
    n_args = vapply(f, function(z) as.integer(z$n_args), 0L),
    n_calls = vapply(f, function(z) length(z$calls), 0L),
    n_callers = vapply(f, function(z) length(z$callers), 0L),
    n_external = vapply(f, function(z) length(z$external), 0L),
    fan_in = vapply(f, function(z) as.integer(z$fan_in), 0L),
    fan_out = vapply(f, function(z) as.integer(z$fan_out), 0L),
    unused = col("unused", NA),
    tested = col("tested", ""),
    coverage = vapply(f, function(z) as.numeric(z$coverage %||% NA), 0),
    file = col("file", ""),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}
