test_that("TEST-INR-807: Clarity Table 3 requires all eight measurement headers per frequency", {
  upload <- withr::local_tempdir()
  records <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  device_ids <- sprintf("DTEST%03d", 1:7)
  hardware_ids <- sprintf("NODE%04d", 1:7)
  site_codes <- sprintf("LAB%d", 1:7)
  organization <- "TEST-ORG"
  monitors <- data.frame(
    label = paste0("CN-", seq_along(device_ids)), type = "Clarity", hardware_id = hardware_ids,
    api_id = device_ids, org_id = organization, site_code = site_codes,
    site_name = paste("Test site", seq_along(device_ids)), sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  archive_folder <- file.path(upload, "CSV", "Clarity", "Clarity.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  hourly <- data.frame(
    datasourceId = device_ids, sourceId = hardware_ids, sourceType = "node", outputFrequency = "hour",
    startOfPeriod = "2026-03-01T05:00:00Z", endOfPeriod = "2026-03-01T06:00:00Z",
    locationLatitude = 28, locationLongitude = -82,
    pm2_5ConcMass1HourMean.raw = 12, pm2_5ConcMass1HourMean.value = 10,
    no2Conc1HourMean.raw = 9, no2Conc1HourMean.value = 8,
    temperatureInternal1HourMean.raw = 25, temperatureInternal1HourMean.value = 24,
    relHumidInternal1HourMean.raw = 45, relHumidInternal1HourMean.value = 44
  )
  daily <- hourly
  daily$outputFrequency <- "day"
  daily$startOfPeriod <- "2026-03-01T00:00:00Z"
  daily$endOfPeriod <- "2026-03-02T00:00:00Z"
  names(daily) <- sub("1HourMean", "24HourMean", names(hourly), fixed = TRUE)
  omitted_hourly <- c(
    "pm2_5ConcMass1HourMean.raw", "no2Conc1HourMean.raw",
    "temperatureInternal1HourMean.value", "relHumidInternal1HourMean.value"
  )
  omitted_daily <- sub("1HourMean", "24HourMean", omitted_hourly, fixed = TRUE)

  write_archive <- function(index, frequency, data, omitted) {
    filename <- paste0("20260301-20260331_CN_", device_ids[index], "-Test_", site_codes[index],
                       "_", frequency, ".csv")
    utils::write.csv(data[index, setdiff(names(data), omitted), drop = FALSE],
                     file.path(archive_folder, filename), row.names = FALSE)
  }
  for (index in 1:5) {
    write_archive(index, "Daily", daily, c("", omitted_daily)[index])
    write_archive(index, "Hourly", hourly, c("", omitted_hourly)[index])
  }
  write_archive(6, "Daily", daily, "")
  write_archive(7, "Daily", daily, "")
  writeLines("datasourceId,startOfPeriod", file.path(archive_folder, "CL_Hourly_DTEST006-Test.csv"))
  utils::write.csv(hourly[0L, ], file.path(archive_folder, "20260301-20260331_CN_DTEST007-Test_LAB7_Hourly.csv"),
                   row.names = FALSE)

  status_requests <- character()
  history_requests <- list()
  archive_checks <- NULL
  completeness <- NULL
  local_mocked_bindings(
    clarity_get_organization_status = function(organization, clarityKey) {
      stopifnot(identical(organization, "TEST-ORG"), identical(clarityKey, "synthetic"))
      status_requests <<- c(status_requests, organization)
      lapply(hardware_ids, function(node_id) {
        list(
          nodeId = node_id, lastReadingReceivedAt = "2026-04-02T04:55:00Z",
          overallStatus = "healthy", signalLevel = "4", batteryChargePercent = 80,
          summaryPerCategory1 = list(summary = "OK"), summaryPerCategory2 = list(summary = "OK"),
          summaryPerCategory3 = list(summary = "OK"), summaryPerCategory4 = list(summary = "OK"),
          summaryPerCategory5 = list(summary = "OK")
        )
      })
    },
    clarity_get_organization_data = function(orgID, clarityKey, averageTime, startT, endT) {
      stopifnot(identical(orgID, organization), identical(clarityKey, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(orgID, averageTime, startT, endT)
      hourly
    },
    render_report_template = function(template_path, params, output_file) {
      archive_checks <<- params$myData$ArchiveCheck
      completeness <<- params$myData$CompleteCheck
      output_file
    },
    .package = "CoAirSensor"
  )

  generate_clarity_instant_report(
    current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
    clarity_api_key = "synthetic", request_pause_seconds = 0
  )

  expect_identical(status_requests, organization)
  expect_identical(history_requests, list(c(organization, "hour", "2026-03-01T05:00:00Z", "2026-04-01T05:00:00Z")))
  expect_setequal(archive_checks$DeviceID, device_ids)
  expect_equal(nrow(archive_checks), length(device_ids))
  matched <- archive_checks[match(device_ids, archive_checks$DeviceID), ]
  expect_identical(matched$ShortCode, site_codes)
  expect_identical(matched$`Daily Label`, rep("Exist", length(device_ids)))
  expect_identical(matched$`Hourly Label`, rep("Exist", length(device_ids)))
  expect_identical(matched$`Daily Headers`[1L], "Normal")
  expect_identical(matched$`Hourly Headers`[1L], "Normal")
  for (index in seq_along(omitted_daily)) {
    expect_identical(matched$`Daily Headers`[index + 1L], "Missing", info = omitted_daily[index])
    expect_identical(matched$`Hourly Headers`[index + 1L], "Missing", info = omitted_hourly[index])
  }
  expect_identical(matched$`Hourly Headers`[6:7], c("Missing", "Normal"))
  expect_identical(completeness$Time[match(device_ids[6:7], completeness$sensor_index)], rep("Miss: 100.00 %", 2L))
  expect_identical(completeness$`PM25 Raw`[match(device_ids[6:7], completeness$sensor_index)],
                   c("Null", "Miss: 100.00 %"))
})
