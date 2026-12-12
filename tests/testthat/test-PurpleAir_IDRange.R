f15_workbook <- function(root, ids) {
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::addWorksheet(workbook, "ReferenceSiteData")
  monitors <- data.frame(
    Label = paste0("PA-", seq_along(ids)), `API ID` = ids,
    `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = "LAB",
    `Deployed Site Location` = "Synthetic site", `Data Sharing Setting` = "public", Owner = "Test owner",
    check.names = FALSE
  )
  references <- data.frame(`Datasource ID` = "R_TEST", `Site Name` = "Reference site",
                           `Short Code` = "REF", `Collect PM2.5` = TRUE, `Collect NO2` = TRUE,
                           check.names = FALSE)
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
  openxlsx::writeData(workbook, "ReferenceSiteData", references, startRow = 2L)
  openxlsx::saveWorkbook(workbook, file.path(root, "CAMNMonitorTracking.xlsx"))
}

f15_readings <- function() {
  data.frame(time_stamp = "2026-04-01T00:00:00Z", pm2.5_atm = 12, pm2.5_alt = 10, pm2.5_cf_1 = 8,
             temperature = 70, humidity = 42)
}

f15_archives <- function(root, ids) {
  folder <- file.path(root, "CSV", "PurpleAir", "PurpleAir.2026-04-01.2026-04-30")
  dir.create(folder, recursive = TRUE)
  for (id in ids) {
    for (frequency in c("Daily", "Hourly")) {
      name <- paste0("20260401-20260430_PA_", id, "-Owner_LAB_", frequency, "_PM25-atm-alt-T-H.csv")
      write.csv(f15_readings(), file.path(folder, name), row.names = FALSE)
    }
  }
  folder
}

test_that("TC-F15-001: workbook accepts only four through six digit PurpleAir IDs", {
  root <- withr::local_tempdir()
  accepted <- c("1000", "10000", "100000", "999999")
  f15_workbook(root, c("999", accepted, "1000000", "12A4", "12-34", "1e5"))
  read_workbook <- function(directory) read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = directory)$DeviceID
  expect_identical(read_workbook(root), accepted)

  numeric_root <- withr::local_tempdir()
  f15_workbook(numeric_root, c(999, 1000, 10000, 100000, 999999, 1000000, 1234.5))
  expect_identical(read_workbook(numeric_root), accepted)
})

test_that("TC-F15-002: archive and analysis readers keep the valid full ID from each filename", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = root))
  accepted <- c("1000", "10000", "100000", "999999")
  f15_workbook(root, c("999", accepted, "1000000"))
  folder <- f15_archives(root, c("999", accepted, "1000000", "12A4"))
  # An owner or site number cannot supply the ID when the standard ID field is invalid.
  write.csv(f15_readings(), file.path(folder, "20260401-20260430_PA_7777777-Owner_45678-Site_Hourly.csv"), row.names = FALSE)
  write.csv(f15_readings(), file.path(folder, "20260401-20260430_PA_-Owner_45678-Site_Hourly.csv"), row.names = FALSE)
  month <- as.Date("2026-04-01")
  archive <- load_purple_air_data_from_archive(month)
  analysis <- load_data_from_month_purpleAir(month, upload_root_folder = root, records_folder = root)

  expect_equal(nrow(archive$DailyLabel), length(accepted))
  expect_equal(nrow(archive$HourlyLabel), length(accepted))
  for (by_id in list(archive$Daily, archive$Hourly, analysis$PurpleAirDay, analysis$PurpleAirHour)) {
    expect_setequal(names(by_id), accepted)
    expect_identical(vapply(by_id, `[[`, character(1L), "datasourceId"), setNames(names(by_id), names(by_id)))
  }
  expect_setequal(analysis$PurpleAirInfo$DeviceID, accepted)
})

test_that("TC-F15-003: the instant report does not mistake a longer ID for a shorter one", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = root))
  ids <- c("1234", "12345")
  f15_workbook(root, ids)
  f15_archives(root, ids[2L])
  template <- file.path(root, "mock.Rmd")
  writeLines("Synthetic instant report template.", template)

  workflow <- generate_purple_air_instant_report
  mockery::stub(workflow, "check_folder_and_file_structure", function(...) TRUE)
  mockery::stub(workflow, "check_excel_file", function(...) TRUE)
  mockery::stub(workflow, "create_new_folder", function(...) NULL)
  mockery::stub(workflow, "get_multi_sensors_status", function(...) {
    data.frame(sensor_index = ids, last_seen = 1775001600, rssi = -40, pm2.5 = 10, confidence = 90)
  })
  mockery::stub(workflow, "get_single_sensor_data_custom", function(...) f15_readings())
  archive_checks <- NULL
  mockery::stub(workflow, "render_report_template", function(input, params, output_file) {
    archive_checks <<- params$myData$ArchiveTest
    output_file
  })

  workflow(current_date = as.Date("2026-05-02"), upload_root_folder = root, records_root_folder = root,
           api_key = "synthetic", template_path = template, rate_delay_seconds = 0, request_pause_seconds = 0)
  expect_identical(archive_checks$`Daily Label`[match(ids, archive_checks$sensor_index)], c("Non-exist", "Exist"))
  expect_identical(archive_checks$`Hourly Label`[match(ids, archive_checks$sensor_index)], c("Non-exist", "Exist"))
})
