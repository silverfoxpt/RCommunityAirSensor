# Run from the repository root against a temporary package source copy.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
source_copy <- normalizePath(arguments[[1]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")
file <- "R/userSetupHelper.R"
path <- file.path(source_copy, file)
stopifnot(!identical(normalizePath(path, winslash = "/"), normalizePath(file, winslash = "/")))
original <- readBin(path, "raw", n = file.info(path)$size)
original_text <- rawToChar(original)

run_mutation <- function(id, original_line, changed_line, expected_cases) {
  match_positions <- gregexpr(original_line, original_text, fixed = TRUE)[[1]]
  stopifnot(length(match_positions) == 1L, match_positions[1] > 0L)
  log <- file.path("verification/F09", paste0(id, ".log"))
  tryCatch({
    changed <- sub(original_line, changed_line, original_text, fixed = TRUE)
    writeBin(charToRaw(changed), path)
    status <- system2(
      file.path(R.home("bin"), "Rscript.exe"),
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Setup_Environment$")),
      stdout = log, stderr = log
    )
    cat("\nRscript exit code: ", status, "\n", file = log, append = TRUE, sep = "")
    failures <- grep(
      "(Failure|Error) \\('test-Setup_Environment[.]R:",
      readLines(log, warn = FALSE), value = TRUE
    )
    actual_cases <- unique(sub("^.*(TC-F09-[0-9]{3}).*$", "\\1", failures))
    stopifnot(status == 1L, setequal(actual_cases, expected_cases))
    cat(id, "detected by", paste(actual_cases, collapse = ", "), "\n")
  }, finally = writeBin(original, path))
  stopifnot(identical(readBin(path, "raw", n = file.info(path)$size), original))
}

run_mutation(
  "M-F09-001",
  'if (!ask_yes_no(paste("Replace the existing", name, "setting with the new value?"))) next',
  'ask_yes_no(paste("Replace the existing", name, "setting with the new value?"))',
  "TC-F09-001"
)
run_mutation(
  "M-F09-002",
  "env_vars <- c(env_vars, SMTP_API = smtp_api, SMTP_SENDER = smtp_sender)",
  "env_vars <- c(env_vars, SMTP_API = smtp_api)",
  c("TC-F09-001", "TC-F09-004")
)
run_mutation(
  "M-F09-003",
  "defaults <- defaults[!normalize_key(names(defaults)) %in% c(keys, normalize_key(names(values)))]",
  "defaults <- defaults",
  "TC-F09-003"
)
run_mutation(
  "M-F09-004",
  "(has_original && !identical(readLines(env_file, warn = FALSE), original))) {",
  "FALSE) {",
  "TC-F09-006"
)
