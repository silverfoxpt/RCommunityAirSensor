test_that("TC-F18-001: all six report defaults resolve outside the checkout", {
  scratch <- withr::local_tempdir()
  withr::local_dir(scratch)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  reports <- list(render_monthly_analysis_reports, render_monthly_analysis_reports,
                  generate_clarity_instant_report, generate_purple_air_instant_report,
                  qualtrics_generate_weekly_report, qualtrics_generate_monthly_report)
  arguments <- c("pm25_template_path", "no2_template_path", "template_path", "template_path",
                 "rmd_template", "rmd_template")
  filenames <- c("Analysis_TemplatePM2_5.Rmd", "Analysis_TemplateNO2.Rmd", "Report_ClarityTemplate.Rmd",
                 "Report_PurpleAirTemplate.Rmd", "Qualtrics_Weekly_SurveyReportTemplate.Rmd",
                 "Qualtrics_Monthly_SurveyReportTemplate.Rmd")
  defaults <- function() {
    vapply(seq_along(reports), function(i) {
      report <- reports[[i]]
      eval(formals(report)[[arguments[[i]]]], envir = environment(report))
    }, character(1))
  }
  bundled <- file.path(system.file("report-templates", package = "CoAirSensor"), filenames)
  expect_true(all(file.exists(bundled)))
  expect_identical(defaults(), bundled)

  overrides <- file.path(scratch, "user templates")
  dir.create(overrides)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = overrides))
  writeLines("Customized template", file.path(overrides, filenames[[3L]]))
  expected <- bundled
  expected[[3L]] <- normalizePath(file.path(overrides, filenames[[3L]]), winslash = "/")
  expect_identical(defaults(), expected)

  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = file.path(overrides, "missing")))
  expect_error(defaults(), "REPORT_TEMPLATE_FOLDER is not a directory", fixed = TRUE)
})

test_that("TC-F18-002: setup saves and clears an explicitly selected template folder", {
  scratch <- withr::local_tempdir()
  withr::local_dir(scratch)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  template_folder <- file.path(scratch, "operator's report templates")
  dir.create(template_folder)
  chosen_folder <- template_folder
  choose <- TRUE
  approve_replacement <- TRUE
  local_mocked_bindings(
    ask_yes_no = function(prompt) {
      switch(prompt,
        "Do you want to continue with the setup?" = TRUE,
        "Do you want to set or reset the report template folder?" = choose,
        "Replace the existing REPORT_TEMPLATE_FOLDER setting with the new value?" = approve_replacement,
        FALSE
      )
    },
    validate_input = function(prompt, ...) {
      switch(trimws(prompt),
        "Enter the UPLOAD_ROOT_FOLDER path:" = scratch,
        "Enter the RECORDS_ROOT_FOLDER path:" = scratch,
        "Enter the report template folder (blank for bundled templates):" = chosen_folder
      )
    },
    setup_folder_and_file_structure = function(...) NULL,
    setup_excel_file = function(...) NULL,
    .package = "CoAirSensor"
  )
  read_folder <- function() {
    capture.output(setup_helper(testing = TRUE))
    expect_true(readRenviron(".RTestEnviron"))
    Sys.getenv("REPORT_TEMPLATE_FOLDER")
  }
  expected <- normalizePath(template_folder, winslash = "/")
  expect_identical(read_folder(), expected)

  chosen_folder <- ""
  choose <- FALSE
  expect_identical(read_folder(), expected)
  choose <- TRUE
  approve_replacement <- FALSE
  expect_identical(read_folder(), expected)
  approve_replacement <- TRUE
  expect_identical(read_folder(), "")
})

test_that("TC-F18-003: bundled reports stage a copy and use writable output paths", {
  scratch <- withr::local_tempdir()
  withr::local_dir(scratch)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  bundled <- default_report_template("Analysis_TemplatePM2_5.Rmd")
  captured <- NULL
  local_mocked_bindings(
    render = function(input, params, output_file, output_dir, envir) {
      captured <<- list(input = input, output = output_file, dir = output_dir,
                       contents = readLines(input, warn = FALSE))
      "synthetic output"
    },
    .package = "rmarkdown"
  )
  expect_identical(render_report_template(bundled, list()), "synthetic output")
  expect_false(identical(captured$input, bundled))
  expect_identical(captured$contents, readLines(bundled, warn = FALSE))
  expect_identical(captured$dir, getwd())
  expect_false(file.exists(captured$input))

  render_report_template(bundled, list(), output_file = "reports/output.pdf")
  expect_identical(captured$output, as.character(fs::path_abs("reports/output.pdf")))
  expect_false(file.exists(captured$input))

  custom <- file.path(scratch, "custom.Rmd")
  writeLines("My template", custom)
  render_report_template(custom, list())
  expect_identical(captured$input, custom)
  expect_null(captured$dir)
  expect_true(file.exists(custom))
})

test_that("TC-F18-004: explicit analysis paths bypass the configured default", {
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = tempfile("missing-")))
  scratch <- withr::local_tempdir()
  paths <- file.path(scratch, c("chosen-pm.Rmd", "chosen-no2.Rmd"))
  for (path in paths) writeLines(c("---", "title: Custom template", "---"), path)
  observed <- character()
  local_mocked_bindings(
    load_data_from_month_clarity = function(...) list(),
    load_data_from_month_purpleAir = function(...) list(),
    duplicate_data = identity,
    render_report_template = function(template_path, params) {
      observed <<- c(observed, template_path)
      template_path
    },
    .package = "CoAirSensor"
  )
  render_monthly_analysis_reports(as.Date("2026-04-01"), scratch, paths[[1L]], paths[[2L]])
  expect_identical(observed, paths)
})
