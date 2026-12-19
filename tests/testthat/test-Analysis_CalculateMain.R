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

test_that("TEST-DNL-965: all archive readers keep daily files daily after a parent folder rename", {
  parent <- withr::local_tempdir()
  root <- file.path(parent, "Archives")
  flagged_root <- file.path(parent, "Hourly-Archives")
  month <- as.Date("2026-04-01")
  folders <- c(Clarity = "Clarity", `Clarity-Reference` = "Clarity", PurpleAir = "PurpleAir")
  filenames <- c("20260401-20260430_CN_CLA001-Owner_SITE_Daily.csv", "260401-260430_R_TEST_Daily.csv",
                 "PA_Daily_123456-Site.csv")
  paths <- file.path(root, "CSV", names(folders), paste0(folders, ".2026-04-01.2026-04-30"), filenames)
  for (folder in dirname(paths)) dir.create(folder, recursive = TRUE)
  writeLines(c("datasourceId,startOfPeriod", "CLA001,2026-04-01T00:00:00Z"), paths[1L])
  writeLines(c("datasourceId,startOfPeriod", "R_TEST,2026-04-01T00:00:00Z"), paths[2L])
  writeLines(c("time_stamp,pm2.5_atm,pm2.5_alt", "2026-04-01T00:00:00Z,12,9"), paths[3L])

  local_mocked_bindings(
    read_monitor_info_from_monitor_tracking = function(sensor_type, ...) {
      tibble::tibble(DeviceID = if (sensor_type == "Clarity") "CLA001" else "123456")
    },
    read_reference_info_from_monitor_tracking = function(...) tibble::tibble(DatasourceID = "R_TEST"),
    .package = "CoAirSensor"
  )

  check_archives <- function(upload) {
    clarity <- load_clarity_data_from_archive(month, root_folder = upload)
    purpleair <- load_purple_air_data_from_archive(month, root_folder = upload)
    clarity_analysis <- load_data_from_month_clarity(month, upload_root_folder = upload)
    purpleair_analysis <- load_data_from_month_purpleAir(month, upload_root_folder = upload)

    expect_identical(names(clarity$Daily), "CLA001")
    expect_identical(names(purpleair$Daily), "123456")
    expect_identical(basename(clarity$DailyLabel$Filename), filenames[1L])
    expect_identical(basename(purpleair$DailyLabel$Filename), filenames[3L])
    expect_length(clarity$HourlyLabel$Filename, 0L)
    expect_length(purpleair$HourlyLabel$Filename, 0L)
    expect_identical(names(clarity_analysis$Day), "CLA001")
    expect_identical(names(clarity_analysis$DayReference), "R_TEST")
    expect_identical(names(purpleair_analysis$PurpleAirDay), "123456")
    expect_identical(purpleair_analysis$PurpleAirDay[["123456"]]$pm2_5ConcMass24HourMean.value, 9L)
    for (hourly in list(clarity$Hourly, purpleair$Hourly, clarity_analysis$Hour,
                        clarity_analysis$HourReference, purpleair_analysis$PurpleAirHour)) {
      expect_length(hourly, 0L)
    }
  }

  check_archives(root)
  stopifnot(file.rename(root, flagged_root))
  check_archives(flagged_root)
})
