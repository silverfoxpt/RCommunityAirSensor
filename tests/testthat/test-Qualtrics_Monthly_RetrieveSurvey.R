test_that("MQ-F08-U01: a zero-row export preserves the saved monthly responses", {
  # White-box, REQ-MQL-404. The user requires an error and preservation of
  # both April exports and their log entries when the response table is empty.
  withr::local_envvar(QUALTRICS_API_KEY = "mock-token", QUALTRICS_BASE_URL = "caller.example.test")
  root <- withr::local_tempdir()
  export_dir <- file.path(root, "CSV", "Qualtrics", "Monthly")
  dir.create(export_dir, recursive = TRUE)
  response_path <- file.path(export_dir, "Qualtrics_Monthly_Response_monthOf_2026-04-01.csv")
  questions_path <- file.path(export_dir, "QuestionDescription_monthOf_2026-04-01.csv")
  writeLines(c("RecordedDate,ResponseId,RecipientEmail,Q1",
               "2026-04-18 09:00:00,R_old,analyst@example.test,Offline"), response_path)
  writeLines(c("qname,description", "Q1,Previous question description"), questions_path)
  saved_paths <- c(response_path, questions_path)
  saved_hashes <- tools::md5sum(saved_paths)

  survey_id <- "SV_MQApril2026"
  logged_actions <- data.frame(
    OriginDate = rep("2026-04-01", 4L),
    Action = c("CreateSurvey", "SendSurvey", "RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(survey_id, survey_id, basename(saved_paths))
  )
  logged_retrievals <- character()
  local_mocked_bindings(
    get_monthly_log = function(...) logged_actions,
    write_to_monthly_log = function(originDate, neededAction, saveData, root_folder) {
      logged_retrievals <<- c(logged_retrievals, neededAction)
    },
    .package = "CoAirSensor"
  )

  valid_response <- tibble::tibble(
    RecordedDate = as.POSIXct("2026-04-18 11:00:00", tz = "UTC"),
    ResponseId = "R_new", RecipientEmail = "analyst@example.test", Q1 = "Online"
  )
  question_map <- data.frame(qname = "Q1", description = "What is the monitor status?")
  fetched <- valid_response[0L, ]
  attr(fetched, "column_map") <- question_map
  calls <- character()
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) stop("Unexpected credential setup", call. = FALSE),
    fetch_survey = function(surveyID, verbose) {
      calls <<- c(calls, paste("fetch", surveyID))
      fetched
    },
    extract_colmap = function(data) {
      calls <<- c(calls, "column map")
      attr(data, "column_map")
    },
    .package = "qualtRics"
  )

  retrieve_april <- function() {
    qualtrics_retrieve_monthly_response(root, current_date = as.Date("2026-04-18"))
  }
  expect_error(retrieve_april(), "no responses for monthly survey SV_MQApril2026.*2026-04-01")
  expect_identical(calls, "fetch SV_MQApril2026")
  expect_identical(tools::md5sum(saved_paths), saved_hashes)
  expect_length(logged_retrievals, 0L)

  fetched <- valid_response
  attr(fetched, "column_map") <- question_map
  expect_identical(retrieve_april(), list(main = response_path, question_desc = questions_path))
  expect_identical(calls, c(rep("fetch SV_MQApril2026", 2L), "column map"))
  expect_identical(utils::read.csv(response_path)$Q1, "Online")
  expect_identical(utils::read.csv(questions_path), question_map)
  expect_identical(logged_retrievals, c("RetrieveResponse", "RetrieveQuestionDesc"))
})

test_that("monthly retrieval uses and preserves caller-owned Qualtrics settings", {
  caller_settings <- c(
    QUALTRICS_API_KEY = "caller-token",
    QUALTRICS_BASE_URL = "caller.example.test"
  )
  withr::local_envvar(caller_settings)
  local_mocked_bindings(
    checked_workflow_date = identity,
    get_monthly_log = function(...) data.frame(),
    check_not_exist_in_log = function(...) FALSE,
    .package = "CoAirSensor"
  )
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) stop("Unexpected credential setup", call. = FALSE),
    fetch_survey = function(surveyID, verbose) {
      expect_identical(surveyID, "SV_monthly")
      expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
      stop("synthetic fetch error", call. = FALSE)
    },
    .package = "qualtRics"
  )

  retrieve <- function() {
    qualtrics_retrieve_monthly_response(
      upload_root_folder = tempdir(), surveyId = "SV_monthly", current_date = as.Date("2026-04-18")
    )
  }
  expect_false("qualtrics_api_key" %in% names(formals(qualtrics_retrieve_monthly_response)))
  expect_error(retrieve(), "synthetic fetch error", fixed = TRUE)
  expect_identical(Sys.getenv(names(caller_settings)), caller_settings)

  withr::with_envvar(c(QUALTRICS_API_KEY = NA_character_), {
    expect_error(retrieve(), "QUALTRICS_API_KEY", fixed = TRUE)
  })
})
