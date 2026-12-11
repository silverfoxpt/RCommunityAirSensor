# Run with Rscript --vanilla and pass a temporary copy of userSetupHelper.R.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, file.exists(arguments[[1]]))
setup <- new.env(parent = baseenv())
sys.source(arguments[[1]], envir = setup)

scratch <- tempfile("f09-config-")
stopifnot(dir.create(scratch))
test_file <- file.path(scratch, ".RTestEnviron")
writeLines(c(
  "# Existing configuration",
  "CUSTOM_SETTING=keep-me",
  "CLARITYAPI=old-example-key",
  "SMTP_SENDER=reports@example.test",
  "UPLOAD_ROOT_FOLDER=old-output",
  "RECORDS_ROOT_FOLDER=old-records"
), test_file)

# Continue, skip both sensor providers and Qualtrics, then configure SMTP and roots.
answers <- c("yes", "no", "no", "no", "yes", "new-example-smtp-key", "new-output", "new-records")
setup$readline <- function(...) {
  if (length(answers) == 0L) stop("Unexpected setup prompt")
  answer <- answers[[1L]]
  answers <<- answers[-1L]
  answer
}
setup$setup_folder_and_file_structure <- function(...) invisible(NULL)
setup$setup_excel_file <- function(...) invisible(NULL)
setup$writeLines <- function(text, con) {
  stopifnot(identical(con, ".RTestEnviron"), identical(normalizePath(getwd()), normalizePath(scratch)))
  base::writeLines(text, con)
}

cat("Runtime:", R.version.string, "\n")
cat("Synthetic configuration before setup:\n")
cat(readLines(test_file), sep = "\n")
setup_output <- withr::with_dir(scratch, capture.output(setup$setup_helper(testing = TRUE)))
stopifnot(length(answers) == 0L)

cat("\nSMTP prompts:\n")
cat(grep("SMTP", setup_output, value = TRUE), sep = "\n")
cat("\nSynthetic configuration after setup:\n")
cat(readLines(test_file), sep = "\n")
