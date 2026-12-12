# Run from the repository root with a scratch install and the Pandoc directory.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, all(dir.exists(args)))
library(CoAirSensor, lib.loc = args[[1L]])
Sys.setenv(RSTUDIO_PANDOC = args[[2L]])

check_installed_render <- function() {
  work <- withr::local_tempdir("coairsensor-installed-render-")
  withr::local_dir(work)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  filenames <- c("Analysis_TemplatePM2_5.Rmd", "Analysis_TemplateNO2.Rmd",
                 "Report_ClarityTemplate.Rmd", "Report_PurpleAirTemplate.Rmd",
                 "Qualtrics_Weekly_SurveyReportTemplate.Rmd", "Qualtrics_Monthly_SurveyReportTemplate.Rmd")
  bundled <- vapply(filenames, default_report_template, character(1L), USE.NAMES = FALSE)
  package_templates <- system.file("report-templates", package = "CoAirSensor", mustWork = TRUE)
  stopifnot(all(dirname(bundled) == package_templates), all(file.exists(bundled)))
  initial_files <- list.files(package_templates, all.files = TRUE, recursive = TRUE)
  initial_hashes <- tools::md5sum(bundled)
  cat("Six templates resolved from the installed package outside the checkout.\n")

  testthat::local_mocked_bindings(
    load_data_from_month_clarity = function(...) list(),
    load_data_from_month_purpleAir = function(...) list(),
    duplicate_data = identity,
    .package = "CoAirSensor"
  )
  staged <- character()
  record_input <- function(path) staged <<- c(staged, path)
  # Exercise Pandoc and the production output routing without requiring LaTeX.
  trace("render", tracer = bquote({
    .(record_input)(input)
    output_format <- rmarkdown::html_document()
    quiet <- TRUE
  }), where = asNamespace("rmarkdown"), print = FALSE)
  on.exit(untrace("render", where = asNamespace("rmarkdown")), add = TRUE)
  run_analysis <- function() {
    reports <- render_monthly_analysis_reports(as.Date("2026-04-01"), upload_root_folder = work,
                                               debug_turn_on = FALSE)
    c(reports$pm25_output, reports$no2_output)
  }
  outputs <- run_analysis()
  stopifnot(identical(basename(outputs), sub("[.]Rmd$", ".html", filenames[1:2])),
            all(file.exists(outputs)), identical(normalizePath(dirname(outputs)), rep(normalizePath(work), 2L)),
            identical(basename(staged), filenames[1:2]), !any(dir.exists(dirname(staged))))
  cat("Both bundled analysis templates rendered through Pandoc into the caller's directory.\n")

  custom_dir <- file.path(work, "custom templates")
  dir.create(custom_dir)
  custom_pm25 <- file.path(custom_dir, filenames[[1L]])
  writeLines(c("---", "title: Test", 'params:', '  title: ""', "  myData: !r list()",
               "  debugTurnOn: false", "  start_date: null", "---", "", "CUSTOM-PM25-MARKER"), custom_pm25)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = custom_dir))
  outputs <- run_analysis()
  stopifnot(identical(normalizePath(dirname(outputs)), normalizePath(c(custom_dir, work))),
            any(grepl("CUSTOM-PM25-MARKER", readLines(outputs[[1L]], warn = FALSE), fixed = TRUE)),
            identical(normalizePath(staged[[3L]]), normalizePath(custom_pm25)),
            identical(basename(staged[[4L]]), filenames[[2L]]))
  cat("The selected folder supplied PM2.5. NO2 used its bundled fallback.\n")
  stopifnot(identical(list.files(package_templates, all.files = TRUE, recursive = TRUE), initial_files),
            identical(tools::md5sum(bundled), initial_hashes))
  cat("Installed template files and hashes matched before and after rendering.\n")
}

check_installed_render()
