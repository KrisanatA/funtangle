# Walking code: what a function refers to, with lexical scoping.
#
# R looks a name up through the chain of function environments at the time it
# is evaluated. The walker follows that: it visits code in evaluation order and
# keeps a stack of scopes (one per function, innermost first). A name is
# *local* at a given point if a formal argument or an earlier assignment in the
# same or an enclosing function bound it. Only free (non-local) names are
# reported.
#
# Calls are special: when R evaluates `f(x)` it skips bindings that are not
# functions. So a call is shadowed only by a formal argument (usually a
# callback) or by a local assigned a function; `data <- 1; data(x)` still calls
# the global `data()`.

# Returns a list:
#   calls       free names in call position
#   symbols     free names used as values (e.g. lapply(x, helper))
#   qualified   "pkg::fun" references
#   members     R6-style member calls: "self:x", "private:x", "super:x", "Obj$x"
#   usemethod   generic names passed to UseMethod()
#   s3_register run-time S3 registrations, "generic|class|method"
#   complexity  McCabe cyclomatic complexity (1 + decision points)
find_references <- function(formals, body) {
  env <- new.env(parent = emptyenv())
  env$calls <- character()
  env$symbols <- character()
  env$qualified <- character()
  env$members <- character()
  env$usemethod <- character()
  env$s3_register <- character()
  env$complexity <- 1L

  new_scope <- function(parent) {
    s <- new.env(parent = emptyenv())
    s$vars <- character()
    s$funs <- character()
    s$parent <- parent
    s
  }
  bind <- function(scope, nm, is_fun = FALSE) {
    scope$vars <- c(scope$vars, nm)
    if (is_fun) scope$funs <- c(scope$funs, nm)
  }
  is_bound <- function(scope, nm, call = FALSE) {
    while (!is.null(scope)) {
      if (nm %in% (if (call) scope$funs else scope$vars)) {
        return(TRUE)
      }
      scope <- scope$parent
    }
    FALSE
  }
  decide <- function(n = 1L) env$complexity <- env$complexity + as.integer(n)

  is_missing <- function(x) identical(x, quote(expr = ))

  walk_args <- function(args, scope) {
    for (i in seq_along(args)) if (!is_missing(args[[i]])) walk(args[[i]], scope)
  }

  enter_function <- function(fmls, fbody, scope) {
    inner <- new_scope(scope)
    nms <- names(fmls) %||% character()
    for (nm in nms) bind(inner, nm, is_fun = TRUE) # an argument may be a callback
    if (!is.null(fmls)) walk_args(as.list(fmls), inner) # defaults run inside
    walk(fbody, inner)
  }

  # left-hand side of a (possibly complex) assignment, e.g. names(x)[2] <- v
  walk_lhs <- function(lhs, scope, op, nested = FALSE) {
    if (is.symbol(lhs) || (is.character(lhs) && length(lhs) == 1L)) {
      return(as.character(lhs))
    }
    if (!is.call(lhs)) {
      return(NULL)
    }
    head <- lhs[[1]]
    fn <- call_name(lhs)
    if (!is.null(fn) && !(fn %in% c("[", "[[", "$", "@"))) {
      if (nested) env$calls <- c(env$calls, fn) # getter runs for nested targets
      env$calls <- c(env$calls, paste0(fn, "<-")) # replacement function
    } else if (!is.symbol(head)) {
      walk(head, scope)
    }
    if (length(lhs) >= 3L && !(identical(fn, "$") || identical(fn, "@"))) {
      walk_args(as.list(lhs)[-(1:2)], scope)
    }
    if (length(lhs) >= 2L) walk_lhs(lhs[[2]], scope, op, nested = TRUE) else NULL
  }

  walk <- function(x, scope) {
    if (is_missing(x)) {
      return(invisible())
    }
    if (is.symbol(x)) {
      nm <- as.character(x)
      if (nzchar(nm) && !is_bound(scope, nm)) env$symbols <- c(env$symbols, nm)
      return(invisible())
    }
    if (is.pairlist(x) || is.list(x)) {
      walk_args(as.list(x), scope)
      return(invisible())
    }
    if (!is.call(x)) {
      return(invisible())
    }
    head <- x[[1]]
    if (!is.symbol(head)) {
      # obj$method(...) and friends
      if (is.call(head) && length(head) == 3L && is.symbol(head[[1]]) &&
        as.character(head[[1]]) %in% c("$", "@") && is.symbol(head[[3]])) {
        obj <- head[[2]]
        member <- as.character(head[[3]])
        if (is.symbol(obj)) {
          o <- as.character(obj)
          env$members <- c(env$members, if (o %in% c("self", "private", "super")) {
            paste0(o, ":", member)
          } else {
            paste0(o, "$", member)
          })
        }
        walk(obj, scope)
      } else {
        walk(head, scope)
      }
      walk_args(as.list(x)[-1L], scope)
      return(invisible())
    }

    fn <- as.character(head)
    n <- length(x)
    switch(fn,
      "::" = ,
      ":::" = {
        if (n == 3L) {
          env$qualified <- c(env$qualified, paste0(as.character(x[[2]]), "::", as.character(x[[3]])))
        }
        return(invisible())
      },
      "quote" = ,
      "bquote" = ,
      "~" = return(invisible()),
      "$" = ,
      "@" = {
        if (n == 3L) walk(x[[2]], scope)
        return(invisible())
      },
      "function" = ,
      "\\" = {
        enter_function(x[[2]], x[[3]], scope)
        return(invisible())
      },
      "<-" = ,
      "=" = ,
      "<<-" = {
        if (n == 3L) {
          rhs <- x[[3]]
          walk(rhs, scope) # the value is evaluated before the binding exists
          target <- walk_lhs(x[[2]], scope, fn)
          if (!is.null(target) && fn != "<<-") bind(scope, target, is_function_expr(rhs))
          return(invisible())
        }
      },
      "for" = {
        decide()
        if (n == 4L) {
          walk(x[[3]], scope)
          if (is.symbol(x[[2]])) bind(scope, as.character(x[[2]]))
          walk(x[[4]], scope)
          return(invisible())
        }
      },
      "if" = ,
      "while" = ,
      "repeat" = ,
      "&&" = ,
      "||" = decide(),
      "switch" = {
        alts <- names(x)[-(1:2)]
        decide(sum(nzchar(alts %||% character())))
      },
      "UseMethod" = {
        if (n >= 2L && is.character(x[[2]])) env$usemethod <- c(env$usemethod, x[[2]])
      }
    )
    if (fn %in% c("s3_register", "registerS3method") && n >= 3L &&
      is.character(x[[2]]) && is.character(x[[3]])) {
      # run-time S3 registration: s3_register("pkg::generic", "class")
      method <- if (n >= 4L && (is.symbol(x[[4]]) || is.character(x[[4]]))) as.character(x[[4]]) else ""
      env$s3_register <- c(env$s3_register, paste(x[[2]], x[[3]], method, sep = "|"))
    }
    if (fn %in% string_callers && n >= 2L && is.character(x[[2]]) && length(x[[2]]) == 1L) {
      env$calls <- c(env$calls, x[[2]])
    }
    if (fn %in% c("assign", "delayedAssign") && n >= 2L && is.character(x[[2]])) {
      bind(scope, x[[2]], n >= 3L && is_function_expr(x[[3]]))
    }
    if (!is_bound(scope, fn, call = TRUE)) env$calls <- c(env$calls, fn)
    walk_args(as.list(x)[-1L], scope)
    invisible()
  }

  top <- new_scope(NULL)
  if (!is.null(formals)) {
    enter_function(formals, body, top)
  } else {
    walk(body, top)
  }
  calls <- unique(env$calls)
  list(
    calls = setdiff(calls[is_function_name(calls)], r_syntax),
    symbols = unique(env$symbols),
    qualified = unique(env$qualified),
    members = unique(env$members),
    usemethod = unique(env$usemethod),
    s3_register = unique(env$s3_register),
    complexity = env$complexity,
    # how many times each name occurs: the number of call sites
    counts = list(
      calls = tally(env$calls),
      symbols = tally(env$symbols),
      qualified = tally(env$qualified),
      members = tally(env$members)
    )
  )
}

# Named integer vector: how often each value occurs.
tally <- function(x) {
  if (!length(x)) {
    return(integer())
  }
  t <- table(x)
  structure(as.integer(t), names = names(t))
}

# Functions whose first argument names another function as a string.
string_callers <- c("do.call", "match.fun", "Recall", "get", "get0", "getFunction")

# Language constructs that are technically calls but not worth drawing.
r_syntax <- c(
  "if", "for", "while", "repeat", "break", "next", "function", "return",
  "invisible", "missing", "on.exit", "stop", "warning", "UseMethod", "NextMethod",
  "standardGeneric", "callNextMethod"
)

# Ordinary names, replacement functions (`names<-`) and %op% operators; not
# `{`, `<-`, `[`, `+` and friends.
is_function_name <- function(x) {
  grepl("^([[:alpha:]]|[.][[:alpha:]._]|[.]$)[[:alnum:]._]*(<-)?$", x) | grepl("^%.*%$", x)
}

# Name of the function a call calls, without any pkg:: prefix; NULL when the
# head is not a plain or namespaced name.
call_name <- function(x) {
  if (!is.call(x)) {
    return(NULL)
  }
  h <- x[[1]]
  if (is.symbol(h)) {
    return(as.character(h))
  }
  if (is.call(h) && length(h) == 3L && is.symbol(h[[1]]) &&
    as.character(h[[1]]) %in% c("::", ":::") && is.symbol(h[[3]])) {
    return(as.character(h[[3]]))
  }
  NULL
}

is_function_expr <- function(x) {
  is.call(x) && is.symbol(x[[1]]) && as.character(x[[1]]) %in% c("function", "\\")
}

# Match a call's arguments to formal names the way R would (exact names, then
# position), without evaluating anything. Returns a named list.
match_args <- function(call, formals) {
  args <- as.list(call)[-1L]
  nms <- names(args) %||% rep("", length(args))
  out <- list()
  used <- rep(FALSE, length(args))
  for (f in formals) {
    i <- which(nms == f & !used)
    if (length(i)) {
      out[f] <- list(args[[i[1]]])
      used[i[1]] <- TRUE
    }
  }
  pos <- which(!nzchar(nms) & !used)
  for (f in setdiff(formals, names(out))) {
    if (!length(pos)) break
    out[f] <- list(args[[pos[1]]])
    pos <- pos[-1L]
  }
  out
}

# Does a function body (as an expression) evaluate to a function? Used to spot
# function factories: make_adder <- function(n) function(x) x + n
returns_function <- function(body) {
  if (is_function_expr(body)) {
    return(TRUE)
  }
  if (!is.call(body)) {
    return(FALSE)
  }
  fn <- call_name(body)
  if (identical(fn, "{") && length(body) > 1L) {
    last <- body[[length(body)]]
    if (is.symbol(last)) {
      # f <- function(...) ...; f
      for (e in as.list(body)[-c(1L, length(body))]) {
        if (is.call(e) && length(e) == 3L && identical(call_name(e), "<-") &&
          identical(e[[2]], last) && is_function_expr(e[[3]])) {
          return(TRUE)
        }
      }
      return(FALSE)
    }
    return(returns_function(last))
  }
  if (identical(fn, "return") && length(body) == 2L) {
    return(returns_function(body[[2]]))
  }
  if (identical(fn, "(") && length(body) == 2L) {
    return(returns_function(body[[2]]))
  }
  if (identical(fn, "if")) {
    return(any(vapply(as.list(body)[-(1:2)], returns_function, NA)))
  }
  if (!is.null(fn) && fn %in% c("structure", "invisible", "force", "compiler::cmpfun", "cmpfun") &&
    length(body) >= 2L) {
    return(returns_function(body[[2]]))
  }
  FALSE
}
