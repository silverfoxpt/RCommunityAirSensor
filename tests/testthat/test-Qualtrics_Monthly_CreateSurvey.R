test_that("MQ-F02-U01: monthly creation completes only after confirmed publication", {
  # White-box, REQ-MQL-202. The user requires publication before CreateSurvey.
  # The Qualtrics Create Survey Version response identifies the published survey.
  root <- withr::local_tempdir()
  exports <- file.path(root, "CSV", "Exports")
  dir.create(exports, recursive = TRUE)
  update_log <- file.path(exports, "QualtricsUpdateLog.csv")
  writeLines(c("OriginDate,Action", "2026-05-02,UpdateMonthlyTemplate"), update_log)
  month <- as.Date("2026-05-01")
  survey_id <- "SV_MQMayNew2026"
  template_id <- "SV_MQTemplate2026"
  pending <- file.path(exports, "QualtricsMonthlySurveyPending_2026-05-01.txt")
  log <- data.frame(OriginDate = as.Date("2026-04-01"), Action = "CreateSurvey", SaveData = "SV_MQApril2026")
  original_log <- log
  step <- "activation fails"
  calls <- character()

  local_mocked_bindings(
    get_monthly_log = function(root_folder) log,
    get_survey_qsf = function(qualtrics_api_key, surveyID, surveyName) {
      calls <<- c(calls, paste("export", surveyID))
      list(SurveyEntry = list(SurveyName = surveyName))
    },
    create_survey_qsf = function(...) {
      calls <<- c(calls, "import")
      survey_id
    },
    set_qualtrics_survey_active = function(qualtrics_api_key, surveyID) {
      calls <<- c(calls, paste("activate", surveyID))
      if (step == "activation fails") stop("Activation failed")
    },
    publish_survey = function(qualtrics_api_key, surveyID) {
      calls <<- c(calls, paste("publish", surveyID))
      if (step == "publication fails") stop("Publication failed")
      confirmed_id <- if (step == "other survey published") "SV_MQOther2026" else surveyID
      list(result = list(metadata = list(surveyID = confirmed_id, published = step != "unpublished")))
    },
    write_to_monthly_log = function(originDate, neededAction, saveData, root_folder) {
      calls <<- c(calls, "log")
      log <<- rbind(log, data.frame(OriginDate = originDate, Action = neededAction, SaveData = saveData))
    },
    .package = "CoAirSensor"
  )
  create_may <- function() {
    qualtrics_create_monthly_survey(qualtrics_api_key = "mock-token", template_id = template_id,
                                   current_date = as.Date("2026-05-18"), upload_root_folder = root)
  }

  expect_error(create_may(), "Activation failed", fixed = TRUE)
  expect_identical(log, original_log)
  expect_identical(readLines(pending), survey_id)
  activated <- paste("activate", survey_id)
  published <- paste("publish", survey_id)
  expect_identical(calls, c(paste("export", template_id), "import", activated))

  # The update marker gates a new import. A saved pending ID can still finish.
  writeLines("OriginDate,Action", update_log)
  step <- "publication fails"
  expect_error(create_may(), "Publication failed", fixed = TRUE)
  expect_identical(log, original_log)
  expect_identical(readLines(pending), survey_id)

  step <- "unpublished"
  expect_error(create_may(), "Qualtrics did not confirm publication", fixed = TRUE)
  expect_identical(log, original_log)

  step <- "other survey published"
  expect_error(create_may(), "Qualtrics did not confirm publication", fixed = TRUE)
  expect_identical(log, original_log)

  step <- "published"
  expect_identical(create_may(), survey_id)
  expect_identical(log, rbind(original_log, data.frame(OriginDate = month, Action = "CreateSurvey", SaveData = survey_id)))
  expect_false(file.exists(pending))
  expected_calls <- c(paste("export", template_id), "import", activated, rep(c(activated, published), 4L), "log")
  expect_identical(calls, expected_calls)

  expect_null(create_may())
  expect_identical(calls, expected_calls)
})

test_that("MQ-F07-U01: a new monthly import requires at least one update in the selected month", {
  # White-box, REQ-MQL-209. The user's prerequisite is a successful monthly
  # update in the target calendar month. Weekly updates and other months do not qualify.
  root <- withr::local_tempdir()
  decoy <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = decoy)
  selected_exports <- file.path(root, "CSV", "Exports")
  decoy_exports <- file.path(decoy, "CSV", "Exports")
  dir.create(selected_exports, recursive = TRUE)
  dir.create(decoy_exports, recursive = TRUE)
  update_log <- file.path(selected_exports, "QualtricsUpdateLog.csv")
  header <- "OriginDate,Action"
  may_update <- "2026-05-02,UpdateMonthlyTemplate"
  writeLines(c(header, may_update), file.path(decoy_exports, "QualtricsUpdateLog.csv"))

  api_calls <- character()
  completion_log <- character()
  survey_id <- "SV_MQMay2026"
  local_mocked_bindings(
    get_monthly_log = function(root_folder) {
      data.frame(OriginDate = as.Date(character()), Action = character(), SaveData = character())
    },
    get_survey_qsf = function(...) {
      api_calls <<- c(api_calls, "export")
      list()
    },
    create_survey_qsf = function(...) {
      api_calls <<- c(api_calls, "import")
      survey_id
    },
    set_qualtrics_survey_active = function(...) {
      api_calls <<- c(api_calls, "activate")
    },
    publish_survey = function(...) {
      api_calls <<- c(api_calls, "publish")
      list(result = list(metadata = list(surveyID = survey_id, published = TRUE)))
    },
    write_to_monthly_log = function(originDate, neededAction, saveData, root_folder) {
      completion_log <<- c(completion_log, paste(originDate, neededAction, saveData))
    },
    .package = "CoAirSensor"
  )

  create_may <- function() {
    qualtrics_create_monthly_survey("mock-token", "SV_MQTemplate2026",
                                   current_date = as.Date("2026-05-18"), upload_root_folder = root)
  }
  expect_error(create_may(), "2026-05.*Template update log missing at .*QualtricsUpdateLog\\.csv")
  no_update <- "2026-05.*No successful UpdateMonthlyTemplate entry in .*QualtricsUpdateLog\\.csv"
  writeLines(header, update_log)
  expect_error(create_may(), no_update)

  other_updates <- c(header, "2026-04-30,UpdateMonthlyTemplate", "2026-06-01,UpdateMonthlyTemplate",
                     "2025-05-18,UpdateMonthlyTemplate", "2026-05-18,UpdateWeeklyTemplate")
  writeLines(other_updates, update_log)
  expect_error(create_may(), no_update)
  expect_length(api_calls, 0L)
  expect_length(completion_log, 0L)
  expect_identical(list.files(selected_exports), "QualtricsUpdateLog.csv")

  # Each positive fixture starts with no completion entry.
  writeLines(c(other_updates, may_update), update_log)
  expect_identical(create_may(), survey_id)
  writeLines(c(other_updates, may_update, "2026-05-17,UpdateMonthlyTemplate"), update_log)
  expect_identical(create_may(), survey_id)
  expect_identical(api_calls, rep(c("export", "import", "activate", "publish"), 2L))
  expect_identical(completion_log, rep("2026-05-01 CreateSurvey SV_MQMay2026", 2L))
})
