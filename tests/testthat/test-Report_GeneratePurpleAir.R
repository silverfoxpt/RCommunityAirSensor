test_that("TEST-INR-806: PurpleAir Table 3 checks archive identity and timestamp headers", {
  upload <- withr::local_tempdir()
  records <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  sensor_ids <- c("12345", "123456")
  monitors <- data.frame(
    label = c("PA-1", "PA-2"), type = "PurpleAir", hardware_id = c("PA1", "PA2"),
    api_id = sensor_ids, org_id = "TEST-ORG", site_code = c("LAB", "PARK"),
    site_name = c("Lab", "Park"), sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  archive_folder <- file.path(upload, "CSV", "PurpleAir", "PurpleAir.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  readings <- data.frame(
    time_stamp = "2026-03-01T05:00:00Z", sensor_index = sensor_ids,
    pm2.5_atm = c(12, 19), pm2.5_alt = c(10, 18), pm2.5_cf_1 = c(8, 16),
    temperature = c(70, 72), humidity = c(42, 53)
  )
  write_archive <- function(id, frequency, data) {
    filename <- paste0("20260301-20260331_PA_", id, "-Test_LAB_", frequency, "_PM25-atm-alt-T-H.csv")
    utils::write.csv(data, file.path(archive_folder, filename), row.names = FALSE)
  }
  write_archive("12345", "Daily", readings[1L, ])
  write_archive("12345", "Hourly", readings[1L, ])
  write_archive("123456", "Daily", readings[2L, names(readings) != "sensor_index"])
  write_archive("123456", "Hourly", readings[2L, names(readings) != "time_stamp"])

  status_requests <- character()
  history_requests <- character()
  archive_checks <- NULL
  local_mocked_bindings(
    get_multi_sensors_status = function(sensor_ids, neededFields, api_key) {
      stopifnot(identical(sensor_ids, "12345,123456"), identical(api_key, "synthetic"))
      status_requests <<- c(status_requests, sensor_ids)
      last_seen <- as.numeric(as.POSIXct("2026-04-02 04:55:00", tz = "UTC"))
      data.frame(
        sensor_index = readings$sensor_index, last_seen = last_seen,
        rssi = c(-40, -60), pm2.5 = readings$pm2.5_atm, confidence = c(80, 90)
      )
    },
    get_single_sensor_data_custom = function(sensor_id, neededFields, starting, ending, gap, api_key) {
      stopifnot(sensor_id %in% sensor_ids, identical(api_key, "synthetic"))
      history_requests <<- c(history_requests, sensor_id)
      readings[readings$sensor_index == sensor_id, ]
    },
    render_report_template = function(template_path, params, output_file) {
      archive_checks <<- params$myData$ArchiveTest
      output_file
    },
    .package = "CoAirSensor"
  )

  generate_purple_air_instant_report(
    current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
    api_key = "synthetic", rate_delay_seconds = 0, request_pause_seconds = 0
  )

  expect_identical(status_requests, "12345,123456")
  expect_identical(sort(history_requests), sensor_ids)
  expect_setequal(archive_checks$sensor_index, sensor_ids)
  expect_equal(nrow(archive_checks), 2L)
  matched <- archive_checks[match(sensor_ids, archive_checks$sensor_index), ]
  expect_identical(matched$`Daily Label`, c("Exist", "Exist"))
  expect_identical(matched$`Hourly Label`, c("Exist", "Exist"))
  expect_identical(matched$`Daily Headers`, c("Normal", "Missing"))
  expect_identical(matched$`Hourly Headers`, c("Normal", "Missing"))
})
