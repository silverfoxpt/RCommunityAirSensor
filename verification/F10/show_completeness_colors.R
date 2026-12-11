# Run with Rscript --vanilla and pass a temporary copy of the relevant source tree.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
source_copy <- arguments[[1L]]

find_function <- function(expressions, name) {
  definitions <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1L]], quote(`<-`)) &&
      identical(expr[[2L]], as.name(name))
  }, expressions)
  stopifnot(length(definitions) == 1L)
  definitions[[1L]]
}

show_colors <- function(platform) {
  report_env <- new.env(parent = globalenv())
  report_env$`%>%` <- magrittr::`%>%`
  report_env$params <- list(debugTurnOn = TRUE)
  template <- file.path(source_copy, "data-raw", paste0("Report_", platform, "Template.Rmd"))
  code <- knitr::purl(text = readLines(template, warn = FALSE), documentation = 0,
                     quiet = TRUE, envir = report_env)
  expressions <- parse(text = code)
  for (name in c("check_yellow_highlight_condition", "check_red_highlight_condition", "colorColumn")) {
    eval(find_function(expressions, name), report_env)
  }

  sys.source(file.path(source_copy, "R", paste0("Report_Helper", platform, ".R")), report_env)
  sys.source(file.path(source_copy, "R", paste0("Report_Generate", platform, ".R")), report_env)
  generator <- get(paste0("generate_", if (platform == "Clarity") "clarity" else "purple_air",
                          "_instant_report"), envir = report_env)
  eval(find_function(as.list(body(generator)), "summarize_issues"), report_env)
  check_missing <- get(paste0("check_missing_data_report_", if (platform == "Clarity") "clarity" else "purpleAir"),
                       envir = report_env)

  expected <- 720L
  missing <- c(0L, 179L, 180L, 181L)
  recent <- vapply(missing, function(hours) {
    report_env$summarize_issues(list(
      error = NA, spikes = data.frame(), prolonged_sequences = data.frame(),
      missing_timestamps = data.frame(hour = seq_len(hours)), duplicate_timestamps = data.frame()
    ), expected)
  }, character(1))
  archived <- vapply(missing, function(hours) {
    readings <- data.frame(value = rep(1, expected - hours))
    check_missing("synthetic", "value", list(synthetic = readings), expected)
  }, character(1))

  rows <- data.frame(Recent = recent, Archived = archived)
  table <- report_env$colorColumn(flextable::flextable(rows), "Recent")
  table <- report_env$colorColumn(table, "Archived", missing_prefix = "Miss:", no_problem_text = "Full")
  colors <- table$body$styles$cells$background.color$data
  cat("\n", platform, " table backgrounds (", expected, " expected hours)\n", sep = "")
  print(data.frame(
    present = expected - missing,
    missing = missing,
    recent = recent,
    recent_color = colors[, 1L],
    archived = archived,
    archive_color = colors[, 2L]
  ), row.names = FALSE)
}

cat("Runtime:", R.version.string, "\n")
show_colors("Clarity")
show_colors("PurpleAir")
