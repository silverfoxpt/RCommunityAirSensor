test_that("TEST-INR-808: Clarity Appendix B samples up to five archive rows per sensor", {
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

  readings <- function(sensor, start, pm25) {
    end <- as.POSIXct(start, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") + 3600
    data.frame(
      datasourceId = device_ids[sensor], sourceId = hardware_ids[sensor],
      sourceType = "node", outputFrequency = "hour",
      startOfPeriod = start, endOfPeriod = format(end, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      locationLatitude = 28, locationLongitude = -82,
      pm2_5ConcMass1HourMean.raw = pm25, pm2_5ConcMass1HourMean.value = pm25 - 0.5,
      no2Conc1HourMean.raw = pm25 / 2, no2Conc1HourMean.value = pm25 / 2 - 0.25,
      temperatureInternal1HourMean.raw = 20 + pm25 / 4, temperatureInternal1HourMean.value = 19.5 + pm25 / 4,
      relHumidInternal1HourMean.raw = 40 + pm25 / 4, relHumidInternal1HourMean.value = 41 + pm25 / 4
    )
  }
  archives <- list(
    readings(1L, sprintf("2026-03-08T%02d:00:00Z", 0:7), 10:17),
    readings(2L, sprintf("2026-03-08T%02d:00:00Z", 6:8), 90:92)
  )
  history <- readings(1:2, "2026-03-08T07:00:00Z", c(55, 65))
  archive_folder <- file.path(upload, "CSV", "Clarity", "Clarity.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  filenames <- paste0("20260301-20260331_CN_", device_ids, "-Test_", site_codes, "_Hourly.csv")
  for (index in seq_along(archives)) {
    utils::write.csv(archives[[index]], file.path(archive_folder, filenames[index]), row.names = FALSE)
  }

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
      history
    },
    render_report_template = function(template_path, params, output_file) {
      captured <<- list(template = template_path, params = params)
      output_file
    },
    .package = "CoAirSensor"
  )

  generate_clarity_instant_report(
    current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
    clarity_api_key = "synthetic", request_pause_seconds = 0, timezone = "America/New_York"
  )
  expect_identical(status_requests, organization)
  expect_identical(history_requests, list(c(organization, "hour", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z")))

  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd",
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
  source_keys <- paste(source_rows$datasourceId, c(large_times, small_times))
  fields <- c(
    `PM25 Raw` = "pm2_5ConcMass1HourMean.raw", `PM25 Value` = "pm2_5ConcMass1HourMean.value",
    `NO2 Raw` = "no2Conc1HourMean.raw", `NO2 Value` = "no2Conc1HourMean.value",
    `Temp Raw` = "temperatureInternal1HourMean.raw", `Temp Value` = "temperatureInternal1HourMean.value",
    `Humid. Raw` = "relHumidInternal1HourMean.raw", `Humid. Value` = "relHumidInternal1HourMean.value"
  )

  draws <- lapply(c(101L, 202L), function(seed) {
    appendix <- withr::with_seed(seed, eval(code, envir = new.env(parent = template_env)),
                                 .rng_kind = "Mersenne-Twister", .rng_sample_kind = "Rejection")
    sampled <- appendix$body$dataset
    expect_identical(as.integer(table(factor(sampled$ID, levels = device_ids))), c(5L, 3L))
    keys <- paste(sampled$ID, sampled$Time)
    matched <- match(keys, source_keys)
    expect_false(anyNA(matched))
    expect_identical(anyDuplicated(keys), 0L)
    expect_setequal(sampled$Time[sampled$ID == device_ids[2L]], small_times)
    for (column in names(fields)) {
      expect_identical(as.numeric(sampled[[column]]), as.numeric(source_rows[[fields[[column]]]][matched]),
                       info = column)
    }
    sort(sampled$Time[sampled$ID == device_ids[1L]])
  })
  expect_false(identical(draws[[1L]], draws[[2L]]))

  template_env$params$myData$Archived$Hourly <- list(DTEST001 = tibble::tibble(
    datasourceId = character(), startOfPeriod = character()
  ))
  expect_output(eval(code, envir = new.env(parent = template_env)),
                "No archived hourly readings are available for this month.", fixed = TRUE)
})
