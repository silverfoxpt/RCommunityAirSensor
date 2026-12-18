test_that("TEST-ANL-973: site priorities order metadata and both sets of readings", {
  info <- data.frame(
    DeviceID = c("A100", "123456", "C002", "R001", "C005", "C003", "C004"),
    ShortCode = c("AAA", "MNR", "MNR", "MNR", "SYD", "BBB", "AAA"),
    Subtype = c("Non-park", "Co-located", "Co-located", "Reference", "Co-located", "Park", "Park"),
    Type = c("Clarity", "PurpleAir", "Clarity", "Reference", "Clarity", "Clarity", "Clarity")
  )
  daily <- c(A100 = 10, `123456` = 20, C002 = 30, R001 = 40, C005 = 50, C003 = 60, C004 = 70)
  hourly <- c(C004 = 71, C003 = 61, C005 = 51, R001 = 41, C002 = 31, `123456` = 21, A100 = 11)
  daily <- lapply(daily, function(reading) data.frame(reading = reading))
  hourly <- lapply(hourly, function(reading) data.frame(reading = reading))
  day_groups <- list(daily[1:3], daily[4:7])
  hour_groups <- list(hourly[1:4], hourly[5:7])
  info_groups <- list(info[1:3, ], info[4:7, ])

  result <- combine_and_sort(day_groups, hour_groups, info_groups)

  expect_identical(result$Info$DeviceID, c("R001", "C002", "123456", "C005", "C004", "C003", "A100"))
  expect_identical(result$Info$ShortCode, c("MNR", "MNR", "MNR", "SYD", "AAA", "BBB", "AAA"))
  expect_identical(vapply(result$Day, `[[`, numeric(1), "reading"),
                   c(R001 = 40, C002 = 30, `123456` = 20, C005 = 50, C004 = 70, C003 = 60, A100 = 10))
  expect_identical(vapply(result$Hour, `[[`, numeric(1), "reading"),
                   c(R001 = 41, C002 = 31, `123456` = 21, C005 = 51, C004 = 71, C003 = 61, A100 = 11))
  expect_identical(combine_and_sort(rev(day_groups), rev(hour_groups), rev(info_groups)), result)
})

test_that("TEST-ANL-013: the report subsets keep the intended devices at both frequencies", {
  input <- list(
    Day = list(C01 = data.frame(reading = 10), C02 = data.frame(reading = 20), C03 = data.frame(reading = 30)),
    Hour = list(C01 = data.frame(reading = 11), C02 = data.frame(reading = 21), C03 = data.frame(reading = 31)),
    Info = data.frame(DeviceID = c("C01", "C02", "C03"), ShortCode = c("MNR", "BBB", "CCC"),
                      Subtype = c("Co-located", "Park", "Non-park"), Type = "Clarity"),
    PurpleAirDay = list(`123450` = data.frame(reading = 40), `123451` = data.frame(reading = 50)),
    PurpleAirHour = list(`123450` = data.frame(reading = 41), `123451` = data.frame(reading = 51)),
    PurpleAirInfo = data.frame(DeviceID = c("123450", "123451"), ShortCode = c("MNR", "BBB"),
                               Subtype = c("Co-located", "Park"), Type = "PurpleAir"),
    DayReference = list(R01 = data.frame(reading = 60)),
    HourReference = list(R01 = data.frame(reading = 61)),
    ReferenceInfo = data.frame(DeviceID = "R01", ShortCode = "MNR", Subtype = "Reference", Type = "Reference")
  )
  expected_devices <- list(
    All = c("R01", "C01", "123450", "C02", "123451", "C03"),
    NoRef = c("C01", "123450", "C02", "123451", "C03"),
    NoPPA = c("R01", "C01", "C02", "C03"),
    NoPPARef = c("C01", "C02", "C03"),
    RefCo = c("R01", "C01", "123450"),
    Park = c("C02", "123451"),
    NonPark = "C03",
    RefCoNoPA = c("R01", "C01"),
    ParkNoPA = "C02",
    NonParkNoPA = "C03"
  )

  result <- duplicate_data(input)

  for (group in names(expected_devices)) {
    suffix <- if (group == "All") "" else group
    expect_identical(result[[paste0("CombinedInfo", suffix)]]$DeviceID, expected_devices[[group]], info = group)
    expect_identical(names(result[[paste0("CombinedDay", suffix)]]), expected_devices[[group]], info = group)
    expect_identical(names(result[[paste0("CombinedHour", suffix)]]), expected_devices[[group]], info = group)
  }
  expect_identical(vapply(result$CombinedDay, `[[`, numeric(1), "reading"),
                   c(R01 = 60, C01 = 10, `123450` = 40, C02 = 20, `123451` = 50, C03 = 30))
  expect_identical(vapply(result$CombinedHour, `[[`, numeric(1), "reading"),
                   c(R01 = 61, C01 = 11, `123450` = 41, C02 = 21, `123451` = 51, C03 = 31))
})
