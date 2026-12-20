test_that("TEST-WQL-110: weekly retrieval supplies the selected report inputs", {
  selected_root <- withr::local_tempdir()
  default_root <- withr::local_tempdir()
  caller_settings <- c(QUALTRICS_API_KEY = "weekly-mock-token", QUALTRICS_BASE_URL = "weekly.example.test")
  withr::local_envvar(c(caller_settings, UPLOAD_ROOT_FOLDER = default_root, TZ = "UTC"))
  withr::local_options(lubridate.week.start = 7L)
  local_mocked_bindings(.workflow_today = function() as.Date("2026-04-10"), .package = "CoAirSensor")

  selected_csv <- file.path(selected_root, "CSV")
  default_csv <- file.path(default_root, "CSV")
  for (csv in c(selected_csv, default_csv)) {
    dir.create(file.path(csv, "Exports"), recursive = TRUE)
    dir.create(file.path(csv, "Qualtrics", "Weekly"), recursive = TRUE)
  }
  dir.create(file.path(selected_csv, "Imports"))
  dir.create(file.path(selected_csv, "QATimeshift"))

  selected_date <- as.Date("2026-04-02")
  week <- "2026-03-29"
  survey_id <- "SV_week_target"
  response_name <- "Qualtrics_Weekly_Response_weekOf_2026-03-29.csv"
  questions_name <- "QuestionDescription_weekOf_2026-03-29.csv"
  selected_log_path <- file.path(selected_csv, "Exports", "QualtricsWeeklyLog.csv")
  selected_exports <- file.path(selected_csv, "Qualtrics", "Weekly")
  response_path <- file.path(selected_exports, response_name)
  questions_path <- file.path(selected_exports, questions_name)

  selected_log <- data.frame(
    OriginDate = rep(c(week, "2026-04-05"), each = 2L),
    Action = rep(c("CreateSurvey", "SendSurvey"), 2L),
    SaveData = rep(c(survey_id, "SV_week_neighbor"), each = 2L)
  )
  utils::write.csv(selected_log, selected_log_path, row.names = FALSE)
  utils::write.csv(data.frame(
    OriginDate = week, Action = c("CreateSurvey", "SendSurvey"), SaveData = "SV_week_default"
  ), file.path(default_csv, "Exports", "QualtricsWeeklyLog.csv"), row.names = FALSE)
  default_exports <- file.path(default_csv, "Qualtrics", "Weekly")
  writeLines(c("RecipientEmail,ResponseId", "decoy@example.test,R_decoy"), file.path(default_exports, response_name))
  writeLines(c("qname,description", "Q1,Decoy question"), file.path(default_exports, questions_name))
  decoy_paths <- list.files(default_root, recursive = TRUE, full.names = TRUE)
  decoy_hashes <- tools::md5sum(decoy_paths)

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::addWorksheet(workbook, "SitesAndHosts")
  monitors <- data.frame(
    Label = c("PA-ALP", "CN-BRV"), Type = c("PurpleAir", "Clarity"),
    `API ID` = c("123456", "D-SYNTHETIC-2"), `Dashboard/API Organization ID` = "TESTORG",
    `Location Short Code` = c("ALP", "BRV"), `Deployed Site Location` = c("Alpha site", "Bravo site"),
    `Data Sharing Setting` = "public", check.names = FALSE
  )
  hosts <- data.frame(
    `Host Contact Person` = c("Alex Host", "Blair Host"),
    Email = c("alex@example.test", "blair@example.test"), `Short Code` = c("ALP", "BRV"),
    check.names = FALSE
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2L)
  openxlsx::saveWorkbook(workbook, file.path(selected_csv, "QATimeshift", "CAMNMonitorTracking_2026-04-01.xlsx"))
  shortlist <- data.frame(
    QuestionID = c("QID20", "QID6"), SensorType = c("PurpleAir", "Clarity"),
    QuestionTag = c("PAQuestion1", "ClarityQuestion1"), QuestionColumnName = "Site Online",
    NotNormalAnswer = NA_character_
  )
  utils::write.csv(shortlist, file.path(selected_csv, "Imports", "WeeklyUpdateQuestion.csv"), row.names = FALSE)

  responses <- data.frame(
    RecordedDate = as.POSIXct(c("2026-04-02 10:00:00", "2026-04-02 09:00:00", "2026-04-02 11:00:00"), tz = "UTC"),
    RecipientEmail = c("blair@example.test", "alex@example.test", "alex@example.test"),
    ResponseId = c("R_blair", "R_alex_early", "R_alex_late"),
    PAQuestion1_1 = c(NA_character_, "Offline", "Online"),
    ClarityQuestion1_1 = c("Intermittent", NA_character_, NA_character_)
  )
  questions <- data.frame(
    qname = c("PAQuestion1_1", "ClarityQuestion1_1"), description = "Is the site online?",
    main = "Site Online", sub = c("123456,PurpleAir,ALP", "D-SYNTHETIC-2,Clarity,BRV"),
    ImportId = c("QID20_1", "QID6_1"), timeZone = NA_character_, choiceId = NA_character_
  )
  attr(responses, "column_map") <- questions

  fetch_calls <- list()
  fetch_fails <- FALSE
  export_error <- "Synthetic Qualtrics response export failure"
  unexpected_call <- function(...) stop("Unexpected external or render call in TEST-WQL-110", call. = FALSE)
  local_mocked_bindings(
    qualtrics_api_credentials = unexpected_call,
    fetch_survey = function(surveyID, verbose) {
      fetch_calls[[length(fetch_calls) + 1L]] <<- list(
        surveyID = surveyID, verbose = verbose, settings = Sys.getenv(names(caller_settings))
      )
      if (fetch_fails) {
        stop(export_error, call. = FALSE)
      }
      responses
    },
    .package = "qualtRics"
  )
  local_mocked_bindings(
    render_report_template = unexpected_call, send_email_smtp2go_attachment = unexpected_call,
    .package = "CoAirSensor"
  )
  httr2::local_mocked_responses(function(req) unexpected_call(req))

  expected_fetch <- list(surveyID = survey_id, verbose = FALSE, settings = caller_settings)
  expect_null(qualtrics_retrieve_weekly_response(selected_date, selected_root))
  expect_identical(fetch_calls, list(expected_fetch))
  expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
  expected_responses <- data.frame(
    RecordedDate = c("2026-04-02 11:00:00", "2026-04-02 10:00:00"),
    RecipientEmail = c("alex@example.test", "blair@example.test"),
    ResponseId = c("R_alex_late", "R_blair"),
    PAQuestion1_1 = c("Online", NA_character_), ClarityQuestion1_1 = c(NA_character_, "Intermittent")
  )
  expect_identical(utils::read.csv(response_path)[names(expected_responses)], expected_responses)
  expect_identical(utils::read.csv(questions_path, colClasses = "character")[names(questions)], questions)
  expect_identical(utils::read.csv(selected_log_path), rbind(selected_log, data.frame(
    OriginDate = week, Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(response_name, questions_name)
  )))

  report <- qualtrics_concentrate_data_from_responses_weekly(selected_date, selected_root)
  expected_report <- data.frame(
    Email = c("alex@example.test", "blair@example.test"), DeviceID = c("123456", "D-SYNTHETIC-2"),
    PAQuestion1 = c("Online", NA_character_), ClarityQuestion1 = c(NA_character_, "Intermittent")
  )
  expect_identical(as.data.frame(report$Responsed[names(expected_report)]), expected_report)
  expect_identical(report$PersonnelInfo$Submitted, c("Yes", "Yes"))

  saved_paths <- c(selected_log_path, response_path, questions_path)
  saved_hashes <- tools::md5sum(saved_paths)
  fetch_fails <- TRUE
  expect_error(qualtrics_retrieve_weekly_response(selected_date, selected_root), export_error, fixed = TRUE)
  expect_identical(fetch_calls, list(expected_fetch, expected_fetch))
  expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
  expect_identical(tools::md5sum(saved_paths), saved_hashes)
  expect_identical(list.files(default_root, recursive = TRUE, full.names = TRUE), decoy_paths)
  expect_identical(tools::md5sum(decoy_paths), decoy_hashes)

  stopifnot(file.rename(questions_path, file.path(selected_root, questions_name)))
  expect_error(qualtrics_generate_weekly_report(selected_date, selected_root), questions_name, fixed = TRUE)
})

test_that("TEST-WQL-111: an empty weekly re-fetch preserves saved data and permits a retry", {
  root <- withr::local_tempdir()
  caller_settings <- c(QUALTRICS_API_KEY = "weekly-mock-token", QUALTRICS_BASE_URL = "weekly.example.test")
  withr::local_envvar(c(caller_settings, TZ = "UTC"))
  withr::local_options(lubridate.week.start = 7L)
  local_mocked_bindings(.workflow_today = function() as.Date("2026-04-10"), .package = "CoAirSensor")

  log_dir <- file.path(root, "CSV", "Exports")
  export_dir <- file.path(root, "CSV", "Qualtrics", "Weekly")
  dir.create(log_dir, recursive = TRUE)
  dir.create(export_dir, recursive = TRUE)

  selected_date <- as.Date("2026-04-02")
  week <- "2026-03-29"
  survey_id <- "SV_week_saved"
  response_name <- "Qualtrics_Weekly_Response_weekOf_2026-03-29.csv"
  questions_name <- "QuestionDescription_weekOf_2026-03-29.csv"
  log_path <- file.path(log_dir, "QualtricsWeeklyLog.csv")
  response_path <- file.path(export_dir, response_name)
  questions_path <- file.path(export_dir, questions_name)

  saved_log <- data.frame(
    OriginDate = week, Action = c("CreateSurvey", "SendSurvey", "RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(survey_id, survey_id, response_name, questions_name)
  )
  saved_responses <- data.frame(
    RecordedDate = "2026-04-02 09:00:00", RecipientEmail = "alex@example.test",
    ResponseId = "R_saved", PAQuestion1_1 = "Offline"
  )
  saved_questions <- data.frame(
    qname = "PAQuestion1_1", description = "Saved question text", main = "Site Online",
    sub = "123456,PurpleAir,ALP", ImportId = "QID20_1", timeZone = NA_character_, choiceId = NA_character_
  )
  utils::write.csv(saved_log, log_path, row.names = FALSE)
  utils::write.csv(saved_responses, response_path, row.names = FALSE)
  utils::write.csv(saved_questions, questions_path, row.names = FALSE)
  saved_paths <- c(response_path, questions_path, log_path)
  saved_hashes <- tools::md5sum(saved_paths)

  retry_responses <- data.frame(
    RecordedDate = as.POSIXct("2026-04-02 11:00:00", tz = "UTC"), RecipientEmail = "alex@example.test",
    ResponseId = "R_retry", PAQuestion1_1 = "Online"
  )
  exported <- retry_responses[0L, ]
  attr(exported, "column_map") <- transform(saved_questions, description = "Empty export question text")

  fetch_calls <- list()
  unexpected_call <- function(...) stop("Unexpected external call in TEST-WQL-111", call. = FALSE)
  local_mocked_bindings(
    qualtrics_api_credentials = unexpected_call,
    fetch_survey = function(surveyID, verbose) {
      fetch_calls[[length(fetch_calls) + 1L]] <<- list(
        surveyID = surveyID, verbose = verbose, settings = Sys.getenv(names(caller_settings))
      )
      exported
    },
    .package = "qualtRics"
  )
  httr2::local_mocked_responses(function(req) unexpected_call(req))

  expected_fetch <- list(surveyID = survey_id, verbose = FALSE, settings = caller_settings)
  export_error <- tryCatch(
    {
      qualtrics_retrieve_weekly_response(selected_date, root)
      ""
    },
    error = conditionMessage
  )
  after_hashes <- tools::md5sum(saved_paths)
  empty_error_pattern <- "no responses|zero rows|empty (response|export)"
  expect_identical(fetch_calls, list(expected_fetch))
  expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
  expect_match(export_error, empty_error_pattern, ignore.case = TRUE)
  expect_identical(after_hashes, saved_hashes)
  expect_identical(utils::read.csv(response_path)$ResponseId, "R_saved")
  expect_identical(utils::read.csv(questions_path)$description, "Saved question text")
  expect_identical(utils::read.csv(log_path), saved_log)

  if (grepl(empty_error_pattern, export_error, ignore.case = TRUE) && identical(after_hashes, saved_hashes)) {
    exported <- retry_responses
    retry_questions <- transform(saved_questions, description = "Updated question text")
    attr(exported, "column_map") <- retry_questions
    expect_null(qualtrics_retrieve_weekly_response(selected_date, root))
    expect_identical(fetch_calls, rep(list(expected_fetch), 2L))
    expect_identical(Sys.getenv(names(caller_settings)), caller_settings)
    expect_identical(utils::read.csv(response_path)$ResponseId, "R_retry")
    expect_identical(utils::read.csv(response_path)$PAQuestion1_1, "Online")
    expect_identical(utils::read.csv(questions_path, colClasses = "character")[names(retry_questions)], retry_questions)
    expect_identical(utils::read.csv(log_path), rbind(saved_log, data.frame(
      OriginDate = week, Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
      SaveData = c(response_name, questions_name)
    )))
  }
})
