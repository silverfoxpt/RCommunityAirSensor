test_that("TEST-ANL-974: PurpleAir raw and calibrated fields use the archive frequency", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "CSV", "PurpleAir", "PurpleAir.2026-04-01.2026-04-30"), recursive = TRUE)
  daily_file <- "PA_Daily_123456.csv"
  hourly_file <- "PA_Hourly_123456.csv"
  files <- data.frame(Filename = c(daily_file, hourly_file), DeviceID = "123456")
  archived_readings <- setNames(
    list(data.frame(pm2.5_atm = 8, pm2.5_alt = 7), data.frame(pm2.5_atm = 13, pm2.5_alt = 11)),
    files$Filename
  )
  local_mocked_bindings(
    purpleair_archive_files = function(folder) files,
    read_purpleair_archive_data = function(files) list(`123456` = archived_readings[[files$Filename]]),
    read_monitor_info_from_monitor_tracking = function(...) data.frame(DeviceID = "123456"),
    .package = "CoAirSensor"
  )

  result <- load_data_from_month_purpleAir(as.Date("2026-04-16"), root, records_folder = root, timezone = "UTC")

  expect_identical(result$PurpleAirDay[["123456"]], data.frame(
    pm2.5_atm = 8, pm2.5_alt = 7, pm2_5ConcMass24HourMean.value = 7, pm2_5ConcMass24HourMean.raw = 8
  ))
  expect_identical(result$PurpleAirHour[["123456"]], data.frame(
    pm2.5_atm = 13, pm2.5_alt = 11, pm2_5ConcMass1HourMean.value = 11, pm2_5ConcMass1HourMean.raw = 13
  ))
})
