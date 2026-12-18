test_that("TEST-INR-809: PurpleAir Appendix B samples up to five archive rows per sensor", {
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

  readings <- function(sensor, start, pm25) {
    data.frame(
      time_stamp = start, sensor_index = sensor, pm2.5_atm = pm25,
      pm2.5_alt = pm25 - 0.5, pm2.5_cf_1 = pm25 - 1, temperature = 60 + pm25 / 4, humidity = 40 + pm25 / 4
    )
  }
  archives <- list(
    readings(sensor_ids[1L], sprintf("2026-03-08T%02d:00:00Z", 0:7), 10:17),
    readings(sensor_ids[2L], sprintf("2026-03-08T%02d:00:00Z", 6:8), 90:92)
  )
  history <- readings(sensor_ids, "2026-03-08T07:00:00Z", c(55, 65))
  archive_folder <- file.path(upload, "CSV", "PurpleAir", "PurpleAir.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  filenames <- paste0("20260301-20260331_PA_", sensor_ids, "-Test_", site_codes, "_Hourly_PM25-atm-alt-T-H.csv")
  for (index in seq_along(archives)) {
    utils::write.csv(archives[[index]], file.path(archive_folder, filenames[index]), row.names = FALSE)
  }

  status_requests <- character()
  history_requests <- list()
  captured <- NULL
  local_mocked_bindings(
    get_multi_sensors_status = function(ids, neededFields, api_key) {
      stopifnot(identical(ids, "12345,123456"), identical(api_key, "synthetic"))
      status_requests <<- c(status_requests, ids)
      last_seen <- as.numeric(as.POSIXct("2026-04-02 03:55:00", tz = "UTC"))
      data.frame(sensor_index = sensor_ids, last_seen = last_seen, rssi = c(-40, -60),
                 pm2.5 = c(55, 65), confidence = c(80, 90))
    },
    get_single_sensor_data_custom = function(id, neededFields, starting, ending, gap, api_key) {
      stopifnot(id %in% sensor_ids, identical(api_key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(id, gap, starting, ending)
      history[history$sensor_index == id, ]
    },
    render_report_template = function(template_path, params, output_file) {
      captured <<- list(template = template_path, params = params)
      output_file
    },
    .package = "CoAirSensor"
  )

  generate_purple_air_instant_report(
    current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
    api_key = "synthetic", rate_delay_seconds = 0, request_pause_seconds = 0, timezone = "America/New_York"
  )
  expect_identical(status_requests, "12345,123456")
  expect_identical(history_requests, lapply(sensor_ids, function(id) {
    c(id, "60", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z")
  }))

  template <- system.file("report-templates", "Report_PurpleAirTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  expect_identical(captured$template, template)
  lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
  setup_start <- which(startsWith(lines, "```{r"))[[1L]]
  status_start <- which(startsWith(lines, "# 1. Current sensors"))
  appendix_start <- which(startsWith(lines, "# Appendix B"))
  section <- lines[c(setup_start:(status_start - 1L), appendix_start:length(lines))]
  template_env <- new.env(parent = environment())
  template_env$`%>%` <- magrittr::`%>%`
  template_env$params <- captured$params
  code <- parse(text = knitr::purl(text = section, documentation = 0, quiet = TRUE, envir = template_env))
  defaults <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, defaults))

  large_times <- c(sprintf("2026-03-07T%02d:00:00-05:00", 19:23),
                   "2026-03-08T00:00:00-05:00", "2026-03-08T01:00:00-05:00", "2026-03-08T03:00:00-04:00")
  small_times <- c("2026-03-08T01:00:00-05:00", "2026-03-08T03:00:00-04:00", "2026-03-08T04:00:00-04:00")
  source_rows <- rbind(archives[[1L]], archives[[2L]])
  source_keys <- paste(source_rows$sensor_index, c(large_times, small_times))
  fields <- c(`PM25 Raw` = "pm2.5_atm", `PM25 Value` = "pm2.5_alt",
              `Temp Value` = "temperature", `Humid. Value` = "humidity")

  draws <- lapply(c(101L, 202L), function(seed) {
    appendix <- withr::with_seed(seed, eval(code, envir = new.env(parent = template_env)),
                                 .rng_kind = "Mersenne-Twister", .rng_sample_kind = "Rejection")
    sampled <- appendix$body$dataset
    expect_identical(sort(unique(sampled$ID)), sensor_ids)
    expect_identical(as.integer(table(factor(sampled$ID, levels = sensor_ids))), c(5L, 3L))
    keys <- paste(sampled$ID, sampled$Time)
    matched <- match(keys, source_keys)
    expect_false(anyNA(matched))
    expect_identical(anyDuplicated(keys), 0L)
    expect_setequal(sampled$Time[sampled$ID == sensor_ids[2L]], small_times)
    for (column in names(fields)) {
      expect_identical(as.numeric(sampled[[column]]), as.numeric(source_rows[[fields[[column]]]][matched]),
                       info = column)
    }
    sort(sampled$Time[sampled$ID == sensor_ids[1L]])
  })
  expect_false(identical(draws[[1L]], draws[[2L]]))
})
