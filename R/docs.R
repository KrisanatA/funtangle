# Documentation: Rd topics for each function.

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
    for (a in aliases) {
      # S4 methods are documented as \alias{generic,Class-method}
      a <- sub("-method$", "", a)
      if (is.null(alias_map[[a]])) alias_map[[a]] <- topic
    }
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

