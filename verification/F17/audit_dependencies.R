# Check an installed package and the R code in the corresponding source tree.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 2L, all(dir.exists(arguments)))
source_dir <- arguments[[1L]]
namespace <- loadNamespace("CoAirSensor", lib.loc = arguments[[2L]])
known_functions <- c(
  ls(namespace, all.names = TRUE), ls(parent.env(namespace), all.names = TRUE),
  ls(baseenv(), all.names = TRUE),
  ":=" # dplyr interprets this operator inside its data-masking verbs.
)

unqualified <- character()
check_body <- function(name, fn) {
  calls <- codetools::findGlobals(fn, merge = FALSE)$functions
  missing <- setdiff(calls, known_functions)
  if (length(missing)) {
    unqualified <<- c(unqualified, paste(name, paste(missing, collapse = ", "), sep = ": "))
  }
}
for (name in ls(namespace, all.names = TRUE)) {
  value <- get(name, envir = namespace, inherits = FALSE)
  if (is.function(value)) check_body(name, value)
}

parse_template <- function(path) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  markers <- grepl("^\\s*```", lines)
  chunks <- cumsum(markers)
  r_openings <- unique(chunks[grepl("^\\s*```\\{r([ ,}]|$)", lines)])
  parse(text = lines[chunks %in% r_openings & !markers], encoding = "UTF-8")
}
paths <- c(
  list.files(file.path(source_dir, "inst", "report-templates"), "[.]Rmd$", full.names = TRUE),
  list.files(file.path(source_dir, "data-raw"), "[.]Rmd$", full.names = TRUE),
  list.files(file.path(source_dir, "vignettes"), "[.]Rmd$", full.names = TRUE)
)
for (path in paths) {
  code <- parse_template(path)
  body <- as.call(c(quote(`{`), as.list(code)))
  fn <- eval(call("function", pairlist(), body))
  check_body(basename(path), fn)
}

# The base months() generic needs a registered method when called on a number.
# Inspect all calls for that pattern and for references to undeclared packages.
references <- new.env(parent = emptyenv())
bare_months <- character()
inspect_calls <- function(expr, file) {
  if (!is.call(expr) && !is.pairlist(expr)) return(invisible(NULL))
  if (is.call(expr)) {
    head <- expr[[1L]]
    if (identical(head, quote(`::`))) {
      key <- paste(as.character(expr[[2L]]), as.character(expr[[3L]]), sep = "::")
      references[[key]] <- file
    }
    if (identical(head, quote(months)) && length(expr) >= 2L && is.numeric(expr[[2L]])) {
      bare_months <<- c(bare_months, file)
    }
  }
  for (child in as.list(expr)) {
    if (!missing(child)) inspect_calls(child, file)
  }
}
for (path in list.files(file.path(source_dir, "R"), "[.]R$", full.names = TRUE)) {
  for (expr in parse(path, encoding = "UTF-8")) inspect_calls(expr, basename(path))
}
for (path in paths) {
  for (expr in parse_template(path)) inspect_calls(expr, basename(path))
}

description <- read.dcf(file.path(source_dir, "DESCRIPTION"))
fields <- intersect(c("Depends", "Imports", "Suggests"), colnames(description))
declarations <- unlist(strsplit(paste(description[1L, fields], collapse = ","), ","))
declared <- c("base", trimws(sub("[(].*$", "", declarations)))
keys <- ls(references, all.names = TRUE)
packages <- unique(sub("::.*", "", keys))
undeclared <- setdiff(packages, declared)
bad_exports <- Filter(function(reference) {
  pieces <- strsplit(reference, "::", fixed = TRUE)[[1L]]
  !(pieces[[2L]] %in% getNamespaceExports(pieces[[1L]]))
}, keys)

summarize <- function(title, findings) {
  cat(title, length(findings), "\n", sep = ": ")
  if (length(findings)) cat(paste0("  ", findings, collapse = "\n"), "\n", sep = "")
}
summarize("Unresolved function lookups", unqualified)
summarize("Bare numeric months() calls", bare_months)
summarize("Undeclared namespaces", undeclared)
summarize("Missing namespace exports", bad_exports)
stopifnot(!length(c(unqualified, bare_months, undeclared, bad_exports)))
