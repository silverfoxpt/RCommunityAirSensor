test_that("MQ-U07: a tracking snapshot copies and replaces the correct month's workbook", {
  root <- withr::local_tempdir()
  source_path <- file.path(root, "CAMNMonitorTracking.xlsx")
  archive <- file.path(root, "CSV", "QATimeshift")
  expected_path <- file.path(archive, "CAMNMonitorTracking_2026-05-01.xlsx")
  date <- as.Date("2026-05-18")
  read_bytes <- function(path) readBin(path, "raw", n = file.size(path))

  openxlsx::write.xlsx(data.frame(Device = "1234"), source_path)
  original_bytes <- read_bytes(source_path)
  copy_original_QAMonitorFile(source_path, archive, date)
  expect_identical(list.files(archive), basename(expected_path))
  expect_identical(read_bytes(expected_path), original_bytes)

  openxlsx::write.xlsx(data.frame(Device = "654321"), source_path, overwrite = TRUE)
  replacement_bytes <- read_bytes(source_path)
  expect_false(identical(replacement_bytes, original_bytes))
  copy_original_QAMonitorFile(source_path, archive, date)
  expect_identical(read_bytes(expected_path), replacement_bytes)
  expect_identical(read_bytes(source_path), replacement_bytes)
})

test_that("MQ-U07: a missing source workbook fails before creating a snapshot", {
  root <- withr::local_tempdir()
  missing_workbook <- file.path(root, "missing.xlsx")
  archive <- file.path(root, "CSV", "QATimeshift")

  expect_error(copy_original_QAMonitorFile(missing_workbook, archive, as.Date("2026-05-18")),
               "Source file not found: .*missing[.]xlsx")
  expect_false(dir.exists(archive))
})

test_that("MQ-U07 and MQ-F03-U03: the unresolved matrix preserves answers and uses one host", {
  # White-box, REQ-MQ-010. The chosen origin applies to the follow-up GET and PUT.
  root <- withr::local_tempdir()
  imports <- file.path(root, "CSV", "Imports")
  dir.create(imports, recursive = TRUE)
  writeLines(c(
    "OriginDate,DeviceID,SiteName,Reason,Resolved",
    "2026-03-01,1234,East,HealthFail,Yes",
    "2026-04-01,1234,East,HealthFail,No"
  ), file.path(imports, "UnresolvedMonitor.csv"))
  question <- list(
    QuestionText = "Has the issue been resolved?",
    DisplayLogic = list(Type = "BooleanExpression"),
    Answers = list("4" = list(Display = "Yes"), "6" = list(Display = "No")),
    AnswerOrder = list("6", "4")
  )
  captured <- new.env(parent = emptyenv())
  local_mocked_bindings(
    get_single_qualtrics_question = function(qualtrics_api_key, surveyID, questionID, base_url) {
      captured$read <- c(surveyID, questionID)
      captured$read_host <- base_url
      list(result = question)
    },
    modify_qualtrics_question = function(qualtrics_api_key, jsonBody, surveyID, questionID, base_url) {
      captured$write <- c(surveyID, questionID)
      captured$write_host <- base_url
      captured$question <- jsonBody
    },
    .package = "CoAirSensor"
  )

  suppressMessages(update_list_unresolved_monitor_qualtrics("dummy-token", "SV-TEMPLATE", "QID66", root,
                                                           base_url = "https://ca1.qualtrics.com"))

  expect_identical(captured$read, c("SV-TEMPLATE", "QID66"))
  expect_identical(captured$write, c("SV-TEMPLATE", "QID66"))
  expect_identical(c(captured$read_host, captured$write_host), rep("https://ca1.qualtrics.com", 2L))
  expect_identical(captured$question$Choices, list("1" = list(Display = "2026-04-01, 1234, East, HealthFail")))
  expect_identical(captured$question$ChoiceOrder, list("1"))
  expect_identical(captured$question[names(question)], question)
})

test_that("MQ-F03-U04: monthly template updates select one host for every question", {
  # White-box, REQ-MQ-010. The monthly entry point passes one origin to the
  # selected matrix question and the two unresolved-monitor questions.
  hosts <- character()
  local_mocked_bindings(
    copy_original_QAMonitorFile = function(...) NULL,
    custom_update_matrix_question_qualtrics = function(qualtrics_api_key, surveyID, questionID, ..., base_url) {
      hosts[[questionID]] <<- base_url
    },
    update_list_unresolved_monitor_qualtrics = function(qualtrics_api_key, surveyId, unresolveQuestionID, ..., base_url) {
      hosts[[unresolveQuestionID]] <<- base_url
    },
    write_to_monthly_template_update_log = function(...) NULL,
    .package = "CoAirSensor"
  )
  questions <- tibble::tibble(QuestionID = "QID1", SensorType = "PurpleAir")
  question_ids <- c("QID1", "QID66", "QID67")

  qualtrics_update_monthly_template_survey("token", "SV-test", questions)
  expect_identical(hosts, stats::setNames(rep("https://usf.az1.qualtrics.com", 3L), question_ids))

  hosts <- character()
  qualtrics_update_monthly_template_survey("token", "SV-test", questions, base_url = "https://ca1.qualtrics.com")
  expect_identical(hosts, stats::setNames(rep("https://ca1.qualtrics.com", 3L), question_ids))
})
