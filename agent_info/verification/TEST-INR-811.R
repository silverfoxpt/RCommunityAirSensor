# Rscript --vanilla TEST-INR-811.R <source-directory> <scratch-parent>
# Requires Pandoc, pdfLaTeX, and pdftools. Keeps the resulting PDF in the scratch directory.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Supply the package source directory and an existing scratch directory.")

verify_purpleair_pdf <- function(source, scratch_parent) {
  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  scratch_parent <- normalizePath(scratch_parent, winslash = "/", mustWork = TRUE)
  scratch <- tempfile("purpleair-instant-pdf-", tmpdir = scratch_parent)
  stopifnot(dir.create(scratch))
  withr::local_dir(scratch)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = NA_character_, PURPLEAPI = NA_character_))
  withr::local_options(list(tinytex.install_packages = FALSE, tinytex.tlmgr.path = unname(Sys.which("tlmgr"))))
  pkgload::load_all(source, quiet = TRUE, export_all = FALSE, helpers = FALSE)
  stopifnot(rmarkdown::pandoc_available(), nzchar(Sys.which("pdflatex")))

  upload <- file.path(scratch, "upload")
  records <- file.path(scratch, "records")
  dir.create(records)
  CoAirSensor::setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(CoAirSensor::setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  sensor_id <- "123456"
  site_code <- "LAB1"
  monitor <- data.frame(
    label = "PA-1", type = "PurpleAir", hardware_id = "PA1", api_id = sensor_id,
    org_id = "TEST-ORG", site_code = site_code, site_name = "Test site", sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitor, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  hourly <- data.frame(
    time_stamp = c("2026-03-08T06:00:00Z", "2026-03-08T07:00:00Z"), sensor_index = sensor_id,
    pm2.5_atm = c(12, 19), pm2.5_alt = c(10, 18), pm2.5_cf_1 = c(8, 16),
    temperature = c(70, 72), humidity = c(42, 48)
  )
  daily <- hourly[1L, ]
  daily$time_stamp <- "2026-03-08T00:00:00Z"
  history <- hourly
  history$pm2.5_alt <- c(18, 20)

  archive <- file.path(upload, "CSV", "PurpleAir", "PurpleAir.2026-03-01.2026-03-31")
  dir.create(archive)
  hourly_csv <- file.path(archive, "20260301-20260331_PA_123456-Test_LAB1_Hourly_PM25-atm-alt-T-H.csv")
  daily_csv <- file.path(archive, "20260301-20260331_PA_123456-Test_LAB1_Daily_PM25-atm-alt-T-H.csv")
  utils::write.csv(hourly, hourly_csv, row.names = FALSE)
  utils::write.csv(daily, daily_csv, row.names = FALSE)

  status_requests <- character()
  history_requests <- list()
  testthat::local_mocked_bindings(
    get_multi_sensors_status = function(ids, neededFields, api_key) {
      stopifnot(identical(ids, sensor_id), identical(api_key, "synthetic"))
      status_requests <<- c(status_requests, ids)
      last_seen <- as.numeric(as.POSIXct("2026-04-01 03:45:00", tz = "UTC"))
      data.frame(sensor_index = sensor_id, last_seen = last_seen, rssi = -45, pm2.5 = 19, confidence = 80)
    },
    get_single_sensor_data_custom = function(id, neededFields, starting, ending, gap, api_key) {
      stopifnot(identical(id, sensor_id), identical(api_key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(id, gap, starting, ending)
      history
    },
    .package = "CoAirSensor"
  )

  template <- system.file("report-templates", "Report_PurpleAirTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  inputs <- c(workbook_path, daily_csv, hourly_csv, template)
  before <- tools::md5sum(inputs)
  cat("Scratch directory:", scratch, "\n")
  CoAirSensor::generate_purple_air_instant_report(
    current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
    api_key = "synthetic", rate_delay_seconds = 0, request_pause_seconds = 0, timezone = "America/New_York"
  )
  stopifnot(
    identical(status_requests, sensor_id),
    identical(history_requests, list(c(sensor_id, "60", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z"))),
    !anyNA(before), identical(tools::md5sum(inputs), before)
  )

  pdf <- file.path(upload, "CSV", "Instant-Report", "2026-04", "Status of Purple Air sensors - 2026-04-02.pdf")
  if (!file.exists(pdf)) stop("PurpleAir PDF missing at ", pdf)
  info <- pdftools::pdf_info(pdf)
  stopifnot(info$pages > 0L)
  pages <- pdftools::pdf_text(pdf)
  text <- gsub("[[:space:]]+", " ", paste(pages, collapse = " "))
  required <- c(sensor_id, site_code, "Hourly data quality assessment", "completeness assessment",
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
  # Join any wrapped timestamp fragments within the Time column.
  time_words <- words[words$y > time_header$y & words$x >= time_header$x - 1L &
                      words$x + words$width <= min(pm25_headers$x), ]
  displayed_times <- paste0(time_words$text[order(time_words$y, time_words$x)], collapse = "")
  sample_time <- "2026-03-08T03:00:00-04:00"
  if (!grepl(sample_time, displayed_times, fixed = TRUE)) {
    stop("Expected Appendix B timestamp missing: ", sample_time)
  }
  cat("TEST-INR-811 passed. PDF pages:", info$pages, "\nPDF:", pdf, "\n")
}

verify_purpleair_pdf(args[[1L]], args[[2L]])
