# Collecting definitions: every function-like object a package defines.
#
# Each definition is a list with
#   name        node name: "fun", "generic,Class" (S4 method), "Class$method" (R6)
#   kind        "function", "s4_generic", "s4_method", "r6_method"
#               (S3 generics and methods are recognised later, in metrics.R)
#   defined_by  "assignment", "assign", "factory", "setGeneric", "setMethod",
#               "setValidity", "R6Class" or "namespace" (installed packages)
#   formals, body, code, file, line
#   generic, class      S4 methods: the generic and the signature
#   r6_class, visibility  R6 methods: the generator and public/private/active
#   created_by          factory-made functions: the call that made them

new_def <- function(name, kind = "function", defined_by = "assignment",
                    formals = NULL, body = NULL, code = character(), file = NA_character_,
                    line = NA_integer_, generic = NA_character_, class = NA_character_,
                    r6_class = NA_character_, visibility = NA_character_,
                    created_by = NA_character_) {
  list(
    name = name, kind = kind, defined_by = defined_by, formals = formals, body = body,
    code = code, file = file, line = line, generic = generic, class = class,
    r6_class = r6_class, visibility = visibility, created_by = created_by
  )
}

# Known functions that return a new function built from their arguments.
known_factories <- c(
  "Vectorize", "Negate", "cmpfun", "memoise", "memoize", "partial", "compose",
  "possibly", "safely", "quietly", "insistently", "slowly", "auto_browse",
  "as_mapper", "as_function", "new_function", "function_factory"
)

# ---------------------------------------------------------------------------
# From source files
# ---------------------------------------------------------------------------

# Returns list(defs = named list of definitions, toplevel = list of
# expressions run when the package is built, r6 = R6 class table).
collect_source_defs <- function(dir) {
  st <- new.env(parent = emptyenv())
  st$defs <- list()
  st$toplevel <- list()
  st$r6 <- list()
  st$candidates <- list() # possible factory products, settled below

  for (file in r_files(dir)) {
    exprs <- tryCatch(
      parse(file, keep.source = TRUE, encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(exprs)) next
    srcrefs <- attr(exprs, "srcref")
    for (i in seq_along(exprs)) {
      top_level_defs(exprs[[i]], srcrefs[[i]], basename(file), st)
    }
  }

  # A call assigned at top level makes a function if it is a known factory,
  # passes a function literal, or calls one of the package's own factories.
  own_factories <- names(Filter(function(d) {
    d$kind == "function" && !is.null(d$body) && returns_function(d$body)
  }, st$defs))
  for (cand in st$candidates) {
    fn <- call_name(cand$rhs)
    fun_arg <- Find(is_function_expr, as.list(cand$rhs)[-1L])
    if (!is.null(fun_arg) || (!is.null(fn) && fn %in% c(known_factories, own_factories))) {
      st$defs[[cand$name]] <- new_def(
        cand$name,
        defined_by = "factory",
        formals = if (!is.null(fun_arg)) fun_arg[[2]],
        body = cand$rhs,
        code = cand$code, file = cand$file, line = cand$line,
        created_by = fn %||% NA_character_
      )
    } else {
      st$toplevel[[length(st$toplevel) + 1L]] <- cand$rhs
    }
  }
  list(defs = st$defs, toplevel = st$toplevel, r6 = st$r6)
}

# Code, file and line of a function literal (keep.source stores its srcref as
# the 4th element), falling back to the enclosing top-level expression.
fun_source <- function(fun, sr, file) {
  fsr <- if (is_function_expr(fun) && length(fun) >= 4L) fun[[4]]
  use <- if (inherits(fsr, "srcref")) fsr else sr
  list(
    code = if (!is.null(use)) clean_utf8(as.character(use)) else character(),
    file = file,
    line = if (!is.null(use)) as.integer(use[[1]]) else NA_integer_
  )
}

top_level_defs <- function(expr, sr, file, st) {
  add <- function(def) st$defs[[def$name]] <- def
  other <- function(e) st$toplevel[[length(st$toplevel) + 1L]] <- e
  fn <- call_name(expr) %||% ""

  # blocks and conditional definitions: if (getRversion() >= "4.0") { ... }
  if (fn == "{") {
    for (e in as.list(expr)[-1L]) top_level_defs(e, sr, file, st)
    return(invisible())
  }
  if (fn == "if") {
    other(expr[[2]])
    for (e in as.list(expr)[-(1:2)]) top_level_defs(e, sr, file, st)
    return(invisible())
  }

  # name <- value (also =, <<-, and chains a <- b <- value)
  names <- character()
  rhs <- expr
  by <- "assignment"
  while (is.call(rhs) && length(rhs) == 3L && (call_name(rhs) %||% "") %in% c("<-", "=", "<<-")) {
    lhs <- rhs[[2]]
    if (is.symbol(lhs) || is.character(lhs)) names <- c(names, as.character(lhs))
    rhs <- rhs[[3]]
  }
  if (!length(names) && fn %in% c("assign", "delayedAssign")) {
    a <- match_args(expr, c("x", "value"))
    if (is.character(a$x) && length(a$x) == 1L && !is.null(a$value)) {
      names <- a$x
      rhs <- a$value
      by <- "assign"
    }
  }
  if (length(names)) {
    if (is_function_expr(rhs)) {
      src <- fun_source(rhs, sr, file)
      for (nm in names) {
        add(new_def(nm,
          defined_by = by, formals = rhs[[2]], body = rhs[[3]],
          code = src$code, file = src$file, line = src$line
        ))
      }
      return(invisible())
    }
    if (identical(call_name(rhs), "R6Class")) {
      r6_class_defs(names[1], rhs, sr, file, st)
      return(invisible())
    }
    if (is.call(rhs)) {
      for (nm in names) {
        st$candidates[[length(st$candidates) + 1L]] <- list(
          name = nm, rhs = rhs, code = clean_utf8(as.character(sr)), file = file,
          line = as.integer(sr[[1]])
        )
      }
      return(invisible())
    }
    other(rhs)
    return(invisible())
  }

  # S4
  if (fn == "setGeneric") {
    a <- match_args(expr, c("name", "def"))
    if (is.character(a$name)) {
      def <- a$def
      src <- fun_source(def, sr, file)
      add(new_def(a$name,
        kind = "s4_generic", defined_by = "setGeneric",
        formals = if (is_function_expr(def)) def[[2]],
        body = if (is_function_expr(def)) def[[3]],
        code = src$code, file = file, line = src$line
      ))
      return(invisible())
    }
  }
  if (fn %in% c("setMethod", "setReplaceMethod")) {
    a <- match_args(expr, c("f", "signature", "definition"))
    if (is.character(a$f) && is_function_expr(a$definition)) {
      generic <- if (fn == "setReplaceMethod") paste0(a$f, "<-") else a$f
      sig <- signature_string(a$signature)
      src <- fun_source(a$definition, sr, file)
      add(new_def(paste0(generic, ",", sig),
        kind = "s4_method", defined_by = "setMethod",
        formals = a$definition[[2]], body = a$definition[[3]],
        code = src$code, file = file, line = src$line, generic = generic, class = sig
      ))
      return(invisible())
    }
  }
  if (fn == "setValidity") {
    a <- match_args(expr, c("Class", "method"))
    if (is.character(a$Class) && is_function_expr(a$method)) {
      src <- fun_source(a$method, sr, file)
      add(new_def(paste0("validity,", a$Class),
        kind = "s4_method", defined_by = "setValidity",
        formals = a$method[[2]], body = a$method[[3]],
        code = src$code, file = file, line = src$line, generic = "validity", class = a$Class
      ))
      return(invisible())
    }
  }
  other(expr)
  invisible()
}

signature_string <- function(sig) {
  if (is.null(sig)) {
    return("ANY")
  }
  if (is.character(sig)) {
    return(paste(sig, collapse = ","))
  }
  if (is.call(sig)) {
    vals <- vapply(as.list(sig)[-1L], function(v) {
      if (is.character(v)) paste(v, collapse = ",") else paste(deparse(v), collapse = "")
    }, "")
    return(paste(vals, collapse = ","))
  }
  paste(deparse(sig), collapse = "")
}

# Gen <- R6Class("Gen", public = list(...), private = list(...), active = list(...))
r6_class_defs <- function(gen, call, sr, file, st) {
  a <- match_args(call, c("classname", "public", "private", "active", "inherit"))
  parent <- if (is.symbol(a$inherit)) as.character(a$inherit) else NA_character_
  methods <- list(public = character(), private = character(), active = character())
  for (vis in c("public", "private", "active")) {
    members <- a[[vis]]
    if (!is.call(members)) next
    items <- as.list(members)[-1L]
    nms <- names(items) %||% rep("", length(items))
    for (j in seq_along(items)) {
      item <- items[[j]]
      if (nzchar(nms[j]) && is_function_expr(item)) {
        src <- fun_source(item, sr, file)
        name <- paste0(gen, "$", nms[j])
        st$defs[[name]] <- new_def(name,
          kind = "r6_method", defined_by = "R6Class",
          formals = item[[2]], body = item[[3]],
          code = src$code, file = file, line = src$line,
          r6_class = gen, visibility = vis
        )
        methods[[vis]] <- c(methods[[vis]], nms[j])
      } else if (!identical(item, quote(expr = ))) {
        st$toplevel[[length(st$toplevel) + 1L]] <- item # field defaults
      }
    }
  }
  st$r6[[gen]] <- list(parent = parent, methods = methods)
}

# ---------------------------------------------------------------------------
# From an installed namespace
# ---------------------------------------------------------------------------

collect_installed_defs <- function(package) {
  ns <- asNamespace(package)
  defs <- list()
  r6 <- list()
  for (nm in sort(ls(ns, all.names = TRUE))) {
    obj <- get0(nm, envir = ns, inherits = FALSE)
    if (startsWith(nm, ".__T__") && is.environment(obj)) {
      # S4 methods table: .__T__generic:pkg holds one method per signature
      generic <- sub("^\\.__T__(.*):[^:]*$", "\\1", nm)
      for (sig in ls(obj, all.names = TRUE)) {
        m <- get(sig, envir = obj)
        if (!is.function(m)) next
        cls <- gsub("#", ",", sig, fixed = TRUE)
        defs[[paste0(generic, ",", cls)]] <- installed_def(
          m, paste0(generic, ",", cls),
          kind = "s4_method", generic = generic, class = cls
        )
      }
      next
    }
    if (inherits(obj, "R6ClassGenerator")) {
      methods <- list(public = character(), private = character(), active = character())
      for (vis in c("public", "private", "active")) {
        fns <- switch(vis,
          public = obj$public_methods, private = obj$private_methods, active = obj$active
        )
        for (m in names(fns)) {
          if (!is.function(fns[[m]])) next
          defs[[paste0(nm, "$", m)]] <- installed_def(fns[[m]], paste0(nm, "$", m),
            kind = "r6_method", r6_class = nm, visibility = vis
          )
          methods[[vis]] <- c(methods[[vis]], m)
        }
      }
      parent <- if (is.symbol(obj$inherit)) as.character(obj$inherit) else NA_character_
      r6[[nm]] <- list(parent = parent, methods = methods)
      next
    }
    if (!is.function(obj) || is.primitive(obj)) next
    kind <- if (methods::is(obj, "standardGeneric")) "s4_generic" else "function"
    defs[[nm]] <- installed_def(obj, nm, kind = kind)
  }
  list(defs = defs, toplevel = list(), r6 = r6)
}

installed_def <- function(f, name, kind = "function", ...) {
  sr <- utils::getSrcref(f)
  code <- clean_utf8(if (!is.null(sr)) as.character(sr) else deparse(f, width.cutoff = 80L))
  new_def(name,
    kind = kind, defined_by = "namespace",
    formals = formals(f), body = body(f), code = code,
    file = if (!is.null(sr)) basename(utils::getSrcFilename(f)) else NA_character_,
    line = if (!is.null(sr)) utils::getSrcLocation(f, "line") else NA_integer_,
    ...
  )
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
