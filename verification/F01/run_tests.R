# Run package tests against an isolated source copy, never the installed package.
# Usage: Rscript --vanilla verification/F01/run_tests.R <source-copy> [filter]
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) %in% 1:2, dir.exists(arguments[[1]]))

# Tests use their own service credentials, root folders and download mode.
Sys.unsetenv(c(
  "PURPLEAPI", "CLARITYAPI", "AUTOMATIC_DOWNLOAD", "QUALTRICS_API_KEY", "QUALTRICS_BASE_URL",
  "QUALTRICS_LIBRARY_ID", "QUALTRICS_MESSAGE_ID", "QUALTRICS_REMINDER_MESSAGE_ID",
  "QUALTRICS_MAILINGLIST_ID", "QUALTRICS_DIRECTORY_ID",
  "QUALTRICS_WEEKLY_TEMPLATE_ID", "QUALTRICS_MONTHLY_TEMPLATE_ID",
  "WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID", "WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID",
  "WEEKLY_QUALTRICS_TEMPLATE_PA_Q3_ID", "WEEKLY_QUALTRICS_TEMPLATE_CL_Q1_ID",
  "WEEKLY_QUALTRICS_TEMPLATE_CL_Q2_ID", "WEEKLY_QUALTRICS_TEMPLATE_CL_Q3_ID",
  "SMTP_API", "SMTP_SENDER", "UPLOAD_ROOT_FOLDER", "RECORDS_ROOT_FOLDER", "REPORT_TEMPLATE_FOLDER"
))

cat("R runtime:", R.version.string, "\n")
cat("Source copy:", normalizePath(arguments[[1]], winslash = "/"), "\n")
cat("Filter:", if (length(arguments) == 2L) arguments[[2]] else "<all>", "\n")
test_filter <- if (length(arguments) == 2L) arguments[[2]] else NULL
testthat::test_local(
  path = arguments[[1]],
  filter = test_filter,
  reporter = "summary",
  stop_on_failure = TRUE
)
