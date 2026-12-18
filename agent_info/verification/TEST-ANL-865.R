# Rscript --vanilla TEST-ANL-865.R <installed-library> <ANL-109-fixture> <scratch-parent>
# Use the fixture directory printed by TEST-ANL-109 and a local Pandoc and pdfLaTeX installation.

copy_april_archives <- function(fixture, upload) {
  platforms <- c("Clarity", "Clarity-Reference", "PurpleAir")
  month_folders <- c("Clarity.2026-04-01.2026-04-30", "Clarity.2026-04-01.2026-04-30",
                     "PurpleAir.2026-04-01.2026-04-30")
  for (i in seq_along(platforms)) {
    source <- file.path(fixture, "upload", "CSV", platforms[[i]], month_folders[[i]])
    destination <- file.path(upload, "CSV", platforms[[i]])
    stopifnot(dir.exists(source), dir.create(destination, recursive = TRUE),
              file.copy(source, destination, recursive = TRUE))
  }
  list.files(upload, pattern = "[.]csv$", recursive = TRUE, full.names = TRUE)
}

check_analysis_outputs <- function(report, upload, pm25_extension) {
  output <- file.path(upload, "CSV", "Analysis-Report", "2026-04")
  expected <- file.path(output, c(paste0("Analysis_TemplatePM2_5.", pm25_extension), "Analysis_TemplateNO2.pdf"))
  actual <- c(report$pm25_output, report$no2_output)
  testthat::expect_identical(normalizePath(actual, winslash = "/", mustWork = TRUE),
                             normalizePath(expected, winslash = "/", mustWork = TRUE))
  testthat::expect_identical(sort(list.files(output)), sort(basename(expected)))
}

check_analysis_pdf <- function(path, section) {
  testthat::expect_identical(rawToChar(readBin(path, "raw", n = 5L)), "%PDF-")
  pages <- pdftools::pdf_text(path)
  text <- gsub("[[:space:]]+", " ", paste(pages, collapse = " "))
  testthat::expect_match(text, "Month of 2026-04", fixed = TRUE)
  testthat::expect_match(text, "Descriptive Statistics", fixed = TRUE)
  testthat::expect_match(text, section, fixed = TRUE)
  testthat::expect_match(text, "Raw & Calibrated Concentrations", fixed = TRUE)
  testthat::expect_no_match(text, "Ignoring unknown labels", fixed = TRUE)
  cat("PDF pages:", length(pages), "\nPDF:", path, "\n")
}

verify_installed_analysis <- function(library_dir, fixture, scratch_parent) {
  library_dir <- normalizePath(library_dir, winslash = "/", mustWork = TRUE)
  fixture <- normalizePath(fixture, winslash = "/", mustWork = TRUE)
  scratch <- tempfile("analysis installed ", tmpdir = normalizePath(scratch_parent, winslash = "/", mustWork = TRUE))
  working_dir <- file.path(scratch, ".work outside checkout")
  stopifnot(dir.create(working_dir, recursive = TRUE))
  withr::local_dir(working_dir)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = NA_character_, RECORDS_ROOT_FOLDER = NA_character_,
                        UPLOAD_ROOT_FOLDER = NA_character_, CLARITYAPI = NA_character_, PURPLEAPI = NA_character_))
  withr::local_options(list(tinytex.install_packages = FALSE, tinytex.tlmgr.path = unname(Sys.which("tlmgr"))))
  stopifnot(rmarkdown::pandoc_available(), nzchar(Sys.which("pdflatex")))
  library(CoAirSensor, lib.loc = library_dir)
  testthat::expect_identical(normalizePath(find.package("CoAirSensor"), winslash = "/", mustWork = TRUE),
                             file.path(library_dir, "CoAirSensor"))

  filenames <- c("Analysis_TemplatePM2_5.Rmd", "Analysis_TemplateNO2.Rmd",
                 "Report_ClarityTemplate.Rmd", "Report_PurpleAirTemplate.Rmd",
                 "Qualtrics_Weekly_SurveyReportTemplate.Rmd", "Qualtrics_Monthly_SurveyReportTemplate.Rmd")
  installed_dir <- system.file("report-templates", package = "CoAirSensor", mustWork = TRUE)
  inventory <- sort(list.files(installed_dir, all.files = TRUE, recursive = TRUE))
  testthat::expect_identical(inventory, sort(filenames))
  bundled_paths <- vapply(filenames, CoAirSensor::default_report_template, character(1L), USE.NAMES = FALSE)
  testthat::expect_identical(normalizePath(bundled_paths, winslash = "/", mustWork = TRUE),
                             file.path(normalizePath(installed_dir, winslash = "/", mustWork = TRUE), filenames))
  installed_hashes <- tools::md5sum(bundled_paths)
  testthat::expect_false(anyNA(installed_hashes))

  default_upload <- file.path(scratch, "default upload")
  override_upload <- file.path(scratch, "override upload")
  records <- file.path(scratch, "records")
  source_workbook <- file.path(fixture, "records", "CAMNMonitorTracking.xlsx")
  stopifnot(dir.create(records), file.copy(source_workbook, records))
  default_archives <- copy_april_archives(fixture, default_upload)
  override_archives <- copy_april_archives(fixture, override_upload)
  testthat::expect_length(default_archives, 8L)
  testthat::expect_length(override_archives, 8L)

  custom_dir <- file.path(scratch, "custom templates")
  stopifnot(dir.create(custom_dir))
  custom_template <- file.path(custom_dir, filenames[[1L]])
  writeLines(c(
    "---", 'title: "Installed template override"', "output:", "  html_document:", "    self_contained: true",
    "params:", '  title: ""', "  myData: !r list()", "  debugTurnOn: true", "  start_date: null", "  timezone: UTC",
    "---", "", "INSTALLED-PM25-OVERRIDE", "", "```{r, echo=FALSE}",
    "readings <- params$myData$CombinedDayNoRef$DTEST001$pm2_5ConcMass24HourMean.raw",
    "stopifnot(isTRUE(all.equal(readings, c(0, 10, 20))))",
    'cat("DTEST001 daily PM2.5: ", paste(readings, collapse = ", "), "\\n", sep = "")',
    'plot(readings, type = "b", xlab = "Observation", ylab = "Daily PM2.5")', "```"
  ), custom_template)
  inputs <- c(default_archives, override_archives, file.path(records, basename(source_workbook)), custom_template)
  input_hashes <- tools::md5sum(inputs)
  testthat::expect_false(anyNA(input_hashes))

  render_inputs <- character()
  render_hashes <- character()
  record_input <- function(path) {
    render_inputs <<- c(render_inputs, normalizePath(path, winslash = "/", mustWork = TRUE))
    render_hashes <<- c(render_hashes, unname(tools::md5sum(path)))
  }
  trace("render", tracer = bquote(.(record_input)(input)), where = asNamespace("rmarkdown"), print = FALSE)
  on.exit(untrace("render", where = asNamespace("rmarkdown")), add = TRUE)

  run_analysis <- function(upload, template_folder = NA_character_) {
    withr::with_envvar(c(REPORT_TEMPLATE_FOLDER = template_folder),
      CoAirSensor::render_monthly_analysis_reports(as.Date("2026-04-16"), upload_root_folder = upload,
                                                   records_folder = records, timezone = "UTC"))
  }
  cat("Scratch directory:", scratch, "\nWorking directory:", getwd(), "\nInstalled library:", library_dir, "\n")
  bundled <- run_analysis(default_upload)
  check_analysis_outputs(bundled, default_upload, "pdf")
  custom <- run_analysis(override_upload, custom_dir)
  check_analysis_outputs(custom, override_upload, "html")

  bundled_calls <- c(1L, 2L, 4L)
  testthat::expect_identical(basename(render_inputs), filenames[c(1L, 2L, 1L, 2L)])
  testthat::expect_identical(render_inputs[[3L]], normalizePath(custom_template, winslash = "/", mustWork = TRUE))
  testthat::expect_false(any(dirname(render_inputs[bundled_calls]) %in% dirname(normalizePath(bundled_paths, winslash = "/"))))
  testthat::expect_false(any(dir.exists(dirname(render_inputs[bundled_calls]))))
  testthat::expect_identical(render_hashes, unname(c(installed_hashes[1:2], input_hashes[custom_template], installed_hashes[2L])))
  testthat::expect_identical(sort(list.files(installed_dir, all.files = TRUE, recursive = TRUE)), inventory)
  testthat::expect_identical(tools::md5sum(bundled_paths), installed_hashes)
  testthat::expect_identical(tools::md5sum(inputs), input_hashes)

  check_analysis_pdf(bundled$pm25_output, "Statistics of raw daily")
  check_analysis_pdf(bundled$no2_output, "Statistics of raw hourly")
  check_analysis_pdf(custom$no2_output, "Statistics of raw hourly")
  html <- paste(readLines(custom$pm25_output, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  testthat::expect_match(html, "INSTALLED-PM25-OVERRIDE", fixed = TRUE)
  testthat::expect_match(html, "DTEST001 daily PM2.5: 0, 10, 20", fixed = TRUE)
  testthat::expect_match(html, "data:image/png;base64,", fixed = TRUE)
  cat("Custom HTML:", custom$pm25_output, "\nTEST-ANL-865 passed.\n")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Supply an installed library, the TEST-ANL-109 fixture, and an existing scratch directory.")
verify_installed_analysis(args[[1L]], args[[2L]], args[[3L]])
