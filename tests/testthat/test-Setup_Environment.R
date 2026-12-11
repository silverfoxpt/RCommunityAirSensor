# REQ-F09-001 and REQ-F09-002: preserve existing settings and collect SMTP sender information.
f09_run_setup <- function(original = NULL, smtp = FALSE, qualtrics = FALSE,
                          replace = character(), fail_rename = FALSE, external_edit = NULL) {
  scratch <- withr::local_tempdir()
  path <- file.path(scratch, ".RTestEnviron")
  if (!is.null(original)) writeLines(original, path)
  prompts <- character()
  uploads <- character()
  records <- character()
  input <- c(
    "Enter your SMTP API key:" = "new-example-key",
    "Enter your SMTP sender email address:" = "new@example.test",
    "Enter the UPLOAD_ROOT_FOLDER path:" = "new-output",
    "Enter the RECORDS_ROOT_FOLDER path:" = "new-records",
    "Enter your Qualtrics API key:" = "qualtrics-example-key",
    "Enter your Qualtrics Library ID:" = "LIB-test",
    "Enter your Qualtrics Message ID:" = "MSG-test",
    "Enter your Qualtrics Reminder Message ID:" = "REM-test",
    "Enter your Qualtrics Mailing List ID:" = "LIST-test",
    "Enter your Qualtrics Directory ID:" = "DIR-test"
  )
  if (fail_rename) {
    local_mocked_bindings(file.rename = function(...) FALSE, .package = "base")
  }
  local_mocked_bindings(
    ask_yes_no = function(prompt) {
      prompts <<- c(prompts, prompt)
      if (startsWith(prompt, "Replace the existing ")) {
        if (!is.null(external_edit)) writeLines(external_edit, path)
        name <- sub("^Replace the existing (.*) setting with the new value[?]$", "\\1", prompt)
        return(name %in% replace)
      }
      switch(prompt,
        "Do you want to continue with the setup?" = TRUE,
        "Do you want to use Qualtrics for QA processing?" = qualtrics,
        "Are you using SMTP for sending emails?" = smtp,
        FALSE
      )
    },
    validate_input = function(prompt, ...) {
      prompt <- trimws(prompt)
      prompts <<- c(prompts, prompt)
      input[[prompt]]
    },
    setup_folder_and_file_structure = function(path) uploads <<- c(uploads, path),
    setup_excel_file = function(path) records <<- c(records, path),
    .package = "CoAirSensor"
  )
  output <- withr::with_dir(scratch, capture.output(setup_helper(testing = TRUE)))
  list(lines = readLines(path), prompts = prompts, output = output, uploads = uploads, records = records)
}

test_that("TC-F09-001: setup saves only approved replacements", {
  original <- c(
    "# Existing config", "", 'CUSTOM_PATH="${F09_OTHER}/settings"', "CLARITYAPI=old-example-value",
    "SMTP_API=old-example-key", "  SMTP_SENDER = old@example.test", "SMTP_SENDER=last@example.test",
    "UPLOAD_ROOT_FOLDER=old-output", "RECORDS_ROOT_FOLDER=old-records"
  )
  result <- f09_run_setup(original, smtp = TRUE, replace = c("SMTP_SENDER", "RECORDS_ROOT_FOLDER"))
  expected <- original
  expected[7] <- "SMTP_SENDER=new@example.test"
  expected[9] <- "RECORDS_ROOT_FOLDER=new-records"
  expect_identical(result$lines, expected)
  expect_identical(
    grep("^Replace the existing ", result$prompts, value = TRUE),
    paste("Replace the existing", c("SMTP_API", "SMTP_SENDER", "UPLOAD_ROOT_FOLDER", "RECORDS_ROOT_FOLDER"),
          "setting with the new value?")
  )
  expect_identical(result$uploads, character())
  expect_identical(result$records, "new-records")
  expect_false(any(grepl("old-example-key|new-example-key", c(result$prompts, result$output))))
})

test_that("TC-F09-002: identical settings leave the existing file intact", {
  original <- c("# Existing config", "  UPLOAD_ROOT_FOLDER  = new-output", "RECORDS_ROOT_FOLDER=new-records",
                "SMTP_SENDER=existing@example.test")
  result <- f09_run_setup(original)
  expect_identical(result$lines, original)
  expect_false(any(startsWith(result$prompts, "Replace the existing ")))
  expect_identical(result$uploads, "new-output")
  expect_identical(result$records, "new-records")
})

test_that("TC-F09-003: generated defaults fill missing Qualtrics settings", {
  original <- c("QUALTRICS_BASE_URL=custom.qualtrics.com", "WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID=CUSTOM",
                "UPLOAD_ROOT_FOLDER=new-output", "RECORDS_ROOT_FOLDER=new-records")
  result <- f09_run_setup(original, qualtrics = TRUE)
  expect_identical(result$lines[seq_along(original)], original)
  expect_true("WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID=QID31" %in% result$lines)
  expect_true("QUALTRICS_API_KEY=qualtrics-example-key" %in% result$lines)
  expect_false(any(startsWith(result$prompts, "Replace the existing ")))
})

test_that("TC-F09-004: SMTP setup asks for the sender and explains SMTP2GO configuration", {
  result <- f09_run_setup(smtp = TRUE)
  expect_identical(result$lines, c("SMTP_API=new-example-key", "SMTP_SENDER=new@example.test",
                                   "UPLOAD_ROOT_FOLDER=new-output", "RECORDS_ROOT_FOLDER=new-records"))
  expect_true("Enter your SMTP sender email address:" %in% result$prompts)
  expect_match(paste(result$output, collapse = "\n"), "Sending > API Keys", fixed = TRUE)
  expect_match(paste(result$output, collapse = "\n"), "Sending > Verified Senders", fixed = TRUE)
})

test_that("TC-F09-005: a failed file replacement preserves settings and stops provisioning", {
  original <- c("# Existing config", "UPLOAD_ROOT_FOLDER=old-output", "RECORDS_ROOT_FOLDER=old-records")
  result <- f09_run_setup(original, replace = "UPLOAD_ROOT_FOLDER", fail_rename = TRUE)
  expect_identical(result$lines, original)
  expect_identical(result$uploads, character())
  expect_identical(result$records, character())
  expect_match(paste(result$output, collapse = "\n"), "Error saving environment variables", fixed = TRUE)
})

test_that("TC-F09-006: an edit during confirmation is kept", {
  original <- c("UPLOAD_ROOT_FOLDER=old-output", "RECORDS_ROOT_FOLDER=old-records")
  external_edit <- c(original, "CUSTOM_SETTING=added-during-setup")
  for (confirmation in list("UPLOAD_ROOT_FOLDER", character())) {
    result <- f09_run_setup(original, replace = confirmation, external_edit = external_edit)
    expect_identical(result$lines, external_edit)
    expect_length(c(result$uploads, result$records), 0L)
    expect_match(paste(result$output, collapse = "\n"), "changed during setup", fixed = TRUE)
  }
})
