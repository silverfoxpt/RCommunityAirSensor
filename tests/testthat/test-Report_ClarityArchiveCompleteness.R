test_that("TEST-INR-107: Clarity archive hours and colors use the UTC month", {
  upload <- withr::local_tempdir()
  records <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  device_ids <- c("DTEST001", "DTEST002")
  hardware_ids <- c("NODE0001", "NODE0002")
  site_codes <- c("LAB1", "LAB2")
  organization <- "TEST-ORG"
  monitors <- data.frame(
    label = c("CN-1", "CN-2"), type = "Clarity", hardware_id = hardware_ids,
    api_id = device_ids, org_id = organization, site_code = site_codes,
    site_name = c("Test site 1", "Test site 2"), sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  readings <- function(sensor, timestamps, raw_pm25) {
    data.frame(
      datasourceId = device_ids[sensor], sourceId = hardware_ids[sensor],
      sourceType = "node", outputFrequency = "hour",
      startOfPeriod = format(timestamps, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      endOfPeriod = format(timestamps + 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      locationLatitude = 28, locationLongitude = -82,
      pm2_5ConcMass1HourMean.raw = raw_pm25, pm2_5ConcMass1HourMean.value = 10,
      no2Conc1HourMean.raw = 9, no2Conc1HourMean.value = 8,
      temperatureInternal1HourMean.raw = 25, temperatureInternal1HourMean.value = 24,
      relHumidInternal1HourMean.raw = 45, relHumidInternal1HourMean.value = 44
    )
  }
  march_start <- as.POSIXct("2026-03-01 00:00:00", tz = "UTC")
  april_start <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC")
  make_archive <- function(sensor, covered_hours) {
    measured <- march_start + (seq_len(covered_hours) - 1L) * 3600
    missing <- march_start + covered_hours * 3600
    # The extra rows carry a missing reading, a duplicate, an off-grid time, and the exclusive end.
    timestamps <- c(measured, missing, measured[2L], missing + 1800, april_start)
    raw_pm25 <- c(0, rep(12, covered_hours - 1L), NA_real_, 12, 12, 12)
    readings(sensor, timestamps, raw_pm25)
  }
  archives <- list(make_archive(1L, 558L), make_archive(2L, 557L))
  reordered <- lapply(archives, function(data) {
    rbind(data[rev(seq_len(nrow(data))), ], data[2L, ])
  })
  variants <- list(original = archives, reordered_with_duplicate = reordered)
  archive_folder <- file.path(upload, "CSV", "Clarity", "Clarity.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  archive_paths <- file.path(archive_folder, paste0(
    "20260301-20260331_CN_", device_ids, "-Test_", site_codes, "_Hourly.csv"
  ))

  status_requests <- character()
  history_requests <- list()
  captured <- NULL
  local_mocked_bindings(
    clarity_get_organization_status = function(org, key) {
      stopifnot(identical(org, organization), identical(key, "synthetic"))
      status_requests <<- c(status_requests, org)
      lapply(hardware_ids, function(node_id) {
        list(
          nodeId = node_id, lastReadingReceivedAt = "2026-04-02T04:00:00Z",
          overallStatus = "healthy", signalLevel = "4", batteryChargePercent = 80,
          summaryPerCategory1 = list(summary = "OK"), summaryPerCategory2 = list(summary = "OK"),
          summaryPerCategory3 = list(summary = "OK"), summaryPerCategory4 = list(summary = "OK"),
          summaryPerCategory5 = list(summary = "OK")
        )
      })
    },
    clarity_get_organization_data = function(org, key, interval, start, end) {
      stopifnot(identical(org, organization), identical(key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(org, interval, start, end)
      readings(seq_along(device_ids), march_start + 5 * 3600, c(14, 18))
    },
    render_report_template = function(template_path, params, output_file) {
      captured <<- list(template = template_path, params = params)
      output_file
    },
    .package = "CoAirSensor"
  )

  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
  setup_start <- which(startsWith(lines, "```{r"))[[1L]]
  status_start <- which(startsWith(lines, "# 1. Current sensors"))
  completeness_start <- which(startsWith(lines, "## 3.1 Archived data assessment"))
  appendix_start <- which(startsWith(lines, "# Appendix A"))
  section <- lines[c(setup_start:(status_start - 1L), completeness_start:(appendix_start - 1L))]
  defaults <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, defaults))

  expected_missing <- c("Miss: 25.00 %", "Miss: 25.13 %")
  expected_colors <- c("#FFEE8C", "#FAA0A0")
  for (variant in names(variants)) {
    for (sensor in seq_along(archive_paths)) {
      utils::write.csv(variants[[variant]][[sensor]], archive_paths[sensor], row.names = FALSE)
    }
    captured <- NULL
    generate_clarity_instant_report(
      current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
      clarity_api_key = "synthetic", request_pause_seconds = 0, timezone = "America/New_York"
    )

    expect_identical(captured$template, template, info = variant)
    complete <- captured$params$myData$CompleteCheck
    expect_identical(sort(complete$sensor_index), device_ids, info = variant)
    complete <- complete[match(device_ids, complete$sensor_index), ]
    expect_identical(complete$ShortCode, site_codes, info = variant)
    expect_identical(complete$`PM25 Raw`, expected_missing, info = variant)
    expect_identical(complete$Time, c("Miss: 24.87 %", "Miss: 25.00 %"), info = variant)

    template_env <- new.env(parent = environment())
    template_env$`%>%` <- magrittr::`%>%`
    template_env$params <- captured$params
    code <- knitr::purl(text = section, documentation = 0, quiet = TRUE, envir = template_env)
    table <- eval(parse(text = code), template_env)
    rows <- match(device_ids, table$body$dataset$ID)
    expect_identical(table$body$dataset$Code[rows], site_codes, info = variant)
    expect_identical(table$body$dataset$`PM25 Raw`[rows], expected_missing, info = variant)
    backgrounds <- table$body$styles$cells$background.color$data
    expect_identical(unname(backgrounds[rows, "PM25 Raw"]), expected_colors, info = variant)
  }
  expected_history <- c(organization, "hour", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z")
  expect_identical(status_requests, rep(organization, length(variants)))
  expect_identical(history_requests, rep(list(expected_history), length(variants)))
})
