test_that("weekly retrieval uses and preserves caller-owned Qualtrics settings", {
  # REQ-WQL-409 applies when retrieval succeeds and when the client raises an error.
  caller_settings <- c(
    QUALTRICS_API_KEY = "caller-token",
    QUALTRICS_BASE_URL = "caller.example.test"
  )
  withr::local_envvar(caller_settings)
  root <- withr::local_tempdir()
  survey_id <- "SV_weekly"
  fetch_fails <- FALSE

  local_mocked_bindings(
    checked_workflow_date = identity,
    get_weekly_log = function(...) data.frame(),
    check_not_exist_in_log = function(...) FALSE,
    get_first_save_data_from_weekly_log = function(...) survey_id,
    write_to_weekly_log = function(...) invisible(NULL),
    .package = "CoAirSensor"
  )
  local_mocked_bindings(write.csv = function(...) invisible(NULL), .package = "utils")
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) stop("Unexpected credential setup", call. = FALSE),
    fetch_survey = function(surveyID, verbose) {
      expect_identical(surveyID, survey_id)
      expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
      if (fetch_fails) {
        stop("synthetic fetch error", call. = FALSE)
      }
      data.frame(RecipientEmail = "person@example.test", RecordedDate = "2026-04-02 10:30:00")
    },
    extract_colmap = function(...) data.frame(qname = "Q1"),
    .package = "qualtRics"
  )

  retrieve <- function() {
    qualtrics_retrieve_weekly_response(as.Date("2026-04-02"), root)
  }

  credential_arguments <- c("qualtrics_api_key", "qualtrics_base_url")
  expect_length(intersect(credential_arguments, names(formals(qualtrics_retrieve_weekly_response))), 0L)
  expect_null(retrieve())
  expect_identical(Sys.getenv(names(caller_settings)), caller_settings)

  fetch_fails <- TRUE
  expect_error(retrieve(), "synthetic fetch error", fixed = TRUE)
  expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
})
