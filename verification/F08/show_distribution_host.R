# Run with Rscript --vanilla and pass a temporary copy of Qualtrics_Helper_Main.R.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, file.exists(arguments[[1]]))

helper <- new.env(parent = baseenv())
helper$`%>%` <- magrittr::`%>%`
# Provide the month-period function used by the existing expiration calculation.
helper$months <- function(n) lubridate::period(month = n)
sys.source(arguments[[1]], envir = helper)

capture_distribution_requests <- function() {
  testthat::local_mocked_bindings(
    req_perform = function(request) {
      cat(request$method, request$url, "\n")
      list(result = list(id = "synthetic-distribution"))
    },
    resp_body_json = identity,
    .package = "httr2"
  )
  request_args <- list(
    qualtrics_api_key = "dummy-token",
    libraryID = "LIB-test",
    messageID = "MSG-test",
    mailingID = "LIST-test",
    qualtricsEmailSubject = "Synthetic subject",
    surveyID = "SURVEY-test"
  )

  cat("Runtime:", R.version.string, "\n")
  cat("Default argument:\n")
  withr::with_envvar(c(QUALTRICS_BASE_URL = NA_character_), {
    invisible(do.call(helper$distribute_qualtrics_survey, request_args))
  })
  cat("Explicit base_url = https://ca1.qualtrics.com:\n")
  invisible(do.call(helper$distribute_qualtrics_survey,
                    c(request_args, list(base_url = "https://ca1.qualtrics.com"))))
  cat("QUALTRICS_BASE_URL = ca1.qualtrics.com, default argument:\n")
  withr::with_envvar(c(QUALTRICS_BASE_URL = "ca1.qualtrics.com"), {
    invisible(do.call(helper$distribute_qualtrics_survey, request_args))
  })
}

capture_distribution_requests()
