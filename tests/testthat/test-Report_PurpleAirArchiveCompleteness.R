test_that("TEST-INR-107: PurpleAir archive hours and colors use the UTC month", {
  upload <- withr::local_tempdir()
  records <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  sensor_ids <- c("12345", "123456")
  site_codes <- c("LAB1", "LAB2")
  monitors <- data.frame(
    label = c("PA-1", "PA-2"), type = "PurpleAir", hardware_id = c("PA1", "PA2"),
    api_id = sensor_ids, org_id = "TEST-ORG", site_code = site_codes,
    site_name = c("Test site 1", "Test site 2"), sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  readings <- function(sensor, timestamps, raw_pm25) {
    data.frame(
      time_stamp = format(timestamps, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      sensor_index = sensor, pm2.5_atm = raw_pm25, pm2.5_alt = 10,
      pm2.5_cf_1 = 8, temperature = 70, humidity = 42
    )
  }
  march_start <- as.POSIXct("2026-03-01 00:00:00", tz = "UTC")
  april_start <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC")
  make_archive <- function(sensor, covered_hours) {
    measured <- march_start + (seq_len(covered_hours) - 1L) * 3600
    missing <- march_start + covered_hours * 3600
    # These rows contribute a missing value, a duplicate, an off-grid time, and the exclusive end.
    timestamps <- c(measured, missing, measured[2L], missing + 1800, april_start)
    raw_pm25 <- c(0, rep(12, covered_hours - 1L), NA_real_, 12, 12, 12)
    readings(sensor, timestamps, raw_pm25)
  }
  archives <- list(make_archive(sensor_ids[1L], 558L), make_archive(sensor_ids[2L], 557L))
  reordered <- lapply(archives, function(data) {
    rbind(data[rev(seq_len(nrow(data))), ], data[2L, ])
  })
  variants <- list(original = archives, reordered_with_duplicate = reordered)
  archive_folder <- file.path(upload, "CSV", "PurpleAir", "PurpleAir.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  archive_paths <- file.path(archive_folder, paste0(
    "20260301-20260331_PA_", sensor_ids, "-Test_", site_codes, "_Hourly_PM25-atm-alt-T-H.csv"
  ))

  status_requests <- character()
  history_requests <- list()
  captured <- NULL
  local_mocked_bindings(
    get_multi_sensors_status = function(ids, neededFields, api_key) {
      stopifnot(identical(ids, "12345,123456"), identical(api_key, "synthetic"))
      status_requests <<- c(status_requests, ids)
      last_seen <- as.numeric(as.POSIXct("2026-04-02 03:55:00", tz = "UTC"))
      data.frame(sensor_index = sensor_ids, last_seen = last_seen, rssi = c(-40, -60),
                 pm2.5 = c(14, 18), confidence = c(80, 90))
    },
    get_single_sensor_data_custom = function(sensor_id, neededFields, starting, ending, gap, api_key) {
      stopifnot(sensor_id %in% sensor_ids, identical(api_key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(sensor_id, gap, starting, ending)
      readings(sensor_id, march_start + 5 * 3600, c(14, 18)[match(sensor_id, sensor_ids)])
    },
    render_report_template = function(template_path, params, output_file) {
      captured <<- list(template = template_path, params = params)
      output_file
    },
    .package = "CoAirSensor"
  )

  template <- system.file("report-templates", "Report_PurpleAirTemplate.Rmd",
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
    generate_purple_air_instant_report(
      current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
      api_key = "synthetic", rate_delay_seconds = 0, request_pause_seconds = 0, timezone = "America/New_York"
    )

    expect_identical(captured$template, template, info = variant)
    complete <- captured$params$myData$CompleteTest
    expect_identical(sort(complete$sensor_index), sensor_ids, info = variant)
    complete <- complete[match(sensor_ids, complete$sensor_index), ]
    expect_identical(complete$ShortCode, site_codes, info = variant)
    expect_identical(complete$`PM25 Raw`, expected_missing, info = variant)
    expect_identical(complete$Timestamp, c("Miss: 24.87 %", "Miss: 25.00 %"), info = variant)

    template_env <- new.env(parent = environment())
    template_env$`%>%` <- magrittr::`%>%`
    template_env$params <- captured$params
    code <- knitr::purl(text = section, documentation = 0, quiet = TRUE, envir = template_env)
    table <- eval(parse(text = code), template_env)
    rows <- match(sensor_ids, table$body$dataset$ID)
    expect_identical(table$body$dataset$Code[rows], site_codes, info = variant)
    expect_identical(table$body$dataset$`PM25 Raw`[rows], expected_missing, info = variant)
    backgrounds <- table$body$styles$cells$background.color$data
    expect_identical(unname(backgrounds[rows, "PM25 Raw"]), expected_colors, info = variant)
  }
  expected_history <- lapply(sensor_ids, function(id) {
    c(id, "60", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z")
  })
  expect_identical(status_requests, rep("12345,123456", length(variants)))
  expect_identical(history_requests, rep(expected_history, length(variants)))
})
