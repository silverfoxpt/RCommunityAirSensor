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

test_that("MQ-U07: the unresolved matrix includes open issues and retains its answers", {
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
    get_single_qualtrics_question = function(qualtrics_api_key, surveyID, questionID) {
      captured$read <- c(surveyID, questionID)
      list(result = question)
    },
    modify_qualtrics_question = function(qualtrics_api_key, jsonBody, surveyID, questionID) {
      captured$write <- c(surveyID, questionID)
      captured$question <- jsonBody
    },
    .package = "CoAirSensor"
  )

  suppressMessages(update_list_unresolved_monitor_qualtrics("dummy-token", "SV-TEMPLATE", "QID66", root))

  expect_identical(captured$read, c("SV-TEMPLATE", "QID66"))
  expect_identical(captured$write, c("SV-TEMPLATE", "QID66"))
  expect_identical(captured$question$Choices, list("1" = list(Display = "2026-04-01, 1234, East, HealthFail")))
  expect_identical(captured$question$ChoiceOrder, list("1"))
  expect_identical(captured$question[names(question)], question)
})
