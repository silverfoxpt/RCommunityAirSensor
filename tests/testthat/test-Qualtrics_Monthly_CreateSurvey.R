test_that("MQ-F02-U01: monthly creation completes only after confirmed publication", {
  # White-box, REQ-MQ-002. The user requires publication before CreateSurvey.
  # The Qualtrics Create Survey Version response identifies the published survey.
  root <- withr::local_tempdir()
  exports <- file.path(root, "CSV", "Exports")
  dir.create(exports, recursive = TRUE)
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
