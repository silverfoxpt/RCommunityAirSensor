# Run with Rscript --vanilla and pass a temporary copy of Download_HelperClarity.R.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, file.exists(arguments[[1]]))

helper <- new.env(parent = baseenv())
helper$`%>%` <- magrittr::`%>%`
sys.source(arguments[[1]], envir = helper)

mock_post <- function(...) list(reportId = "SYNTHETIC")
helper$clarity_post_single_device_report <- mock_post
helper$clarity_post_organization_report <- mock_post
helper$Sys.sleep <- function(seconds) invisible(NULL)

parts <- list(
  "first.csv" = data.frame(datasourceId = "SENSOR-A", startOfPeriod = "2026-01-01T00:00:00Z"),
  "second.csv" = data.frame(datasourceId = "SENSOR-A", startOfPeriod = "2026-01-01T01:00:00Z")
)
files_read <- character()
read_part <- function(url, report_id = NULL) {
  files_read <<- c(files_read, url)
  parts[[url]]
}
helper$clarity_fetch_csv_from_url <- read_part

run_with_poll_response <- function(response, run) {
  requests <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(...) {
      requests <<- requests + 1L
      response
    },
    resp_body_json = identity,
    .package = "httr2"
  )
  result <- run()
  cat("Status polls:", requests, "\n")
  result
}

get_org <- function() {
  helper$clarity_get_organization_data(
    "ORG", "dummy-key", "hour", "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z",
    fetch_csv_func = read_part
  )
}
get_device <- function() {
  helper$clarity_get_single_device_data(
    "SENSOR-A", "ORG", "dummy-key", "hour", "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z"
  )
}

cat("Runtime:", R.version.string, "\n")
cat("\nTwo-file success response:\n")
success <- list(reportId = "SYNTHETIC", reportStatus = "succeeded", urls = as.list(names(parts)))
cat("Files listed:", paste(names(parts), collapse = ", "), "\n")
cat("Fixture timestamps:", paste(dplyr::bind_rows(parts)$startOfPeriod, collapse = ", "), "\n")
retrievers <- list(organization = get_org, device = get_device)
for (scope in names(retrievers)) {
  files_read <- character()
  result <- run_with_poll_response(success, retrievers[[scope]])
  cat(scope, "files read:", paste(files_read, collapse = ", "), "\n")
  cat(scope, "timestamps returned:", paste(result$startOfPeriod, collapse = ", "), "\n")
}

cat("\nProvider-declared failure:\n")
failure <- list(reportId = "SYNTHETIC", reportStatus = "failed", message = "Synthetic report failed")
result <- run_with_poll_response(failure, get_org)
cat("Helper returned:", result, "(type:", typeof(result), ")\n")
tryCatch(dplyr::bind_rows(list(result)),
         error = function(err) cat("Downstream bind_rows error:", conditionMessage(err), "\n"))

cat("\nPoll exhaustion:\n")
pending <- list(reportId = "SYNTHETIC", reportStatus = "in-progress")
result <- run_with_poll_response(pending, function() helper$clarity_poll_report_status("SYNTHETIC", "dummy-key"))
cat("Poll helper returned:", typeof(result), "\n")
run_with_poll_response(pending, function() {
  tryCatch(get_org(),
           error = function(err) cat("Retrieval helper error:", conditionMessage(err), "\n"))
})
