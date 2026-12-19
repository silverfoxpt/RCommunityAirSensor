# Rscript --vanilla TEST-INR-810.R <source-directory> <scratch-parent>
# Requires Pandoc, pdfLaTeX, and pdftools. Keeps the resulting PDF in the scratch directory.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Supply the package source directory and an existing scratch directory.")

verify_clarity_pdf <- function(source, scratch_parent) {
  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  scratch_parent <- normalizePath(scratch_parent, winslash = "/", mustWork = TRUE)
  scratch <- tempfile("clarity-instant-pdf-", tmpdir = scratch_parent)
  stopifnot(dir.create(scratch))
  withr::local_dir(scratch)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = NA_character_, CLARITYAPI = NA_character_))
  withr::local_options(list(tinytex.install_packages = FALSE, tinytex.tlmgr.path = unname(Sys.which("tlmgr"))))
  pkgload::load_all(source, quiet = TRUE, export_all = FALSE, helpers = FALSE)
  stopifnot(rmarkdown::pandoc_available(), nzchar(Sys.which("pdflatex")))

  upload <- file.path(scratch, "upload")
  records <- file.path(scratch, "records")
  dir.create(records)
  CoAirSensor::setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(CoAirSensor::setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  device_id <- "DTEST001"
  site_code <- "LAB1"
  hardware_id <- "NODE0001"
  organization <- "TEST-ORG"
  monitor <- data.frame(
    label = "CN-1", type = "Clarity", hardware_id = hardware_id,
    api_id = device_id, org_id = organization, site_code = site_code,
    site_name = "Test site", sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitor, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  hourly <- data.frame(
    datasourceId = device_id, sourceId = hardware_id, sourceType = "node", outputFrequency = "hour",
    startOfPeriod = c("2026-03-08T06:00:00Z", "2026-03-08T07:00:00Z"),
    endOfPeriod = c("2026-03-08T07:00:00Z", "2026-03-08T08:00:00Z"),
    locationLatitude = 28, locationLongitude = -82,
    pm2_5ConcMass1HourMean.raw = c(12, 19), pm2_5ConcMass1HourMean.value = c(10, 18),
    no2Conc1HourMean.raw = c(8, 9), no2Conc1HourMean.value = c(7, 8),
    temperatureInternal1HourMean.raw = c(24, 25), temperatureInternal1HourMean.value = c(23, 24),
    relHumidInternal1HourMean.raw = c(40, 41), relHumidInternal1HourMean.value = c(39, 40)
  )
  daily <- hourly[1L, ]
  daily$outputFrequency <- "day"
  daily$startOfPeriod <- "2026-03-08T00:00:00Z"
  daily$endOfPeriod <- "2026-03-09T00:00:00Z"
  names(daily) <- sub("1HourMean", "24HourMean", names(hourly), fixed = TRUE)
  history <- hourly
  history$pm2_5ConcMass1HourMean.value <- c(18, 20)

  archive <- file.path(upload, "CSV", "Clarity", "Clarity.2026-03-01.2026-03-31")
  dir.create(archive)
  hourly_csv <- file.path(archive, "20260301-20260331_CN_DTEST001-Test_LAB1_Hourly.csv")
  daily_csv <- file.path(archive, "20260301-20260331_CN_DTEST001-Test_LAB1_Daily.csv")
  utils::write.csv(hourly, hourly_csv, row.names = FALSE)
  utils::write.csv(daily, daily_csv, row.names = FALSE)

  status_requests <- character()
  history_requests <- list()
  testthat::local_mocked_bindings(
    clarity_get_organization_status = function(org, key) {
      stopifnot(identical(org, organization), identical(key, "synthetic"))
      status_requests <<- c(status_requests, org)
      list(list(
        nodeId = hardware_id, lastReadingReceivedAt = "2026-04-02T04:00:00Z",
        overallStatus = "healthy", signalLevel = "4", batteryChargePercent = 80,
        summaryPerCategory1 = list(summary = "OK"), summaryPerCategory2 = list(summary = "OK"),
        summaryPerCategory3 = list(summary = "OK"), summaryPerCategory4 = list(summary = "OK"),
        summaryPerCategory5 = list(summary = "OK")
      ))
    },
    clarity_get_organization_data = function(org, key, interval, start, end) {
      stopifnot(identical(org, organization), identical(key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(org, interval, start, end)
      history
    },
    .package = "CoAirSensor"
  )

  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  inputs <- c(workbook_path, daily_csv, hourly_csv, template)
  before <- tools::md5sum(inputs)
  cat("Scratch directory:", scratch, "\n")
  CoAirSensor::generate_clarity_instant_report(
    current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
    clarity_api_key = "synthetic", request_pause_seconds = 0, timezone = "America/New_York"
  )
  stopifnot(
    identical(status_requests, organization),
    identical(history_requests, list(c(organization, "hour", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z"))),
    !anyNA(before), identical(tools::md5sum(inputs), before)
  )

  pdf <- file.path(upload, "CSV", "Instant-Report", "2026-04", "Status of Clarity sensors - 2026-04-02.pdf")
  if (!file.exists(pdf)) stop("Clarity PDF missing at ", pdf)
  info <- pdftools::pdf_info(pdf)
  stopifnot(info$pages > 0L)
  pages <- pdftools::pdf_text(pdf)
  text <- gsub("[[:space:]]+", " ", paste(pages, collapse = " "))
  required <- c(device_id, site_code, "Hourly data quality assessment", "completeness assessment",
                "Appendix A", "Appendix B")
  missing <- required[!vapply(required, function(fragment) grepl(fragment, text, fixed = TRUE), logical(1L))]
  if (length(missing)) stop("Expected PDF content missing: ", paste(missing, collapse = ", "))
  appendix_page <- tail(grep("Appendix B", pages, fixed = TRUE), 1L)
  words <- pdftools::pdf_data(pdf)[[appendix_page]]
  appendix_y <- intersect(words$y[words$text == "Appendix"], words$y[words$text == "B"])
  if (length(appendix_y) != 1L) stop("Could not locate the Appendix B heading in the PDF.")
  time_header <- words[words$text == "Time" & words$y > appendix_y, ]
  pm25_headers <- words[words$text == "PM25" & words$y > appendix_y, ]
  if (nrow(time_header) != 1L || !nrow(pm25_headers)) stop("Could not locate the Appendix B Time column.")
  # PDF line wrapping can place the rest of the timestamp after values from other columns in the text layer.
  time_words <- words[words$y > time_header$y & words$x >= time_header$x - 1L &
                      words$x + words$width <= min(pm25_headers$x), ]
  displayed_times <- paste0(time_words$text[order(time_words$y, time_words$x)], collapse = "")
  sample_time <- "2026-03-08T03:00:00-04:00"
  if (!grepl(sample_time, displayed_times, fixed = TRUE)) {
    stop("Expected Appendix B timestamp missing: ", sample_time)
  }
  cat("TEST-INR-810 passed. PDF pages:", info$pages, "\nPDF:", pdf, "\n")
}

verify_clarity_pdf(args[[1L]], args[[2L]])
