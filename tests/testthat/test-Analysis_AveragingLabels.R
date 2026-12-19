# REQ-F12-001: EPA's 35 ug/m3 PM2.5 level has a 24-hour averaging period.
f12_expect_pm25_reference <- function(plot) {
  layers <- ggplot2::ggplot_build(plot)$data
  line_heights <- unlist(lapply(layers, function(layer) layer$yintercept))
  expect_true(35 %in% line_heights)

  annotations <- Filter(function(layer) !is.null(layer$label) && 35 %in% layer$y, layers)
  expect_length(annotations, 1L)
  label <- paste(deparse(lapply(annotations, function(layer) layer$label)), collapse = "")
  expect_match(label, "EPA 24-hour reference", fixed = TRUE)
  caption <- paste(plot$labels$caption, collapse = "")
  expect_match(caption, "24-hour limit", fixed = TRUE)
  expect_match(caption, "for reference only", fixed = TRUE)
}

f12_plotter_with_periods <- function(plotter) {
  # Supply the existing date-period functions for isolated execution.
  mockery::stub(plotter, "months", function(n) lubridate::period(month = n))
  mockery::stub(plotter, "days", function(n) lubridate::period(day = n))
  plotter
}

f12_measurements <- function() {
  dates <- seq.Date(as.Date("2026-04-01"), as.Date("2026-04-30"), by = "day")
  data.frame(
    startOfPeriod = paste0(dates, "T05:00:00Z"),
    raw = c(12, 14), calibrated = c(10, 16)
  )
}

test_that("TC-F12-001: the daily PM2.5 plot labels the 24-hour reference", {
  build_plot <- f12_plotter_with_periods(generate_scatter_plot_data)
  plot <- build_plot(f12_measurements(), "raw", "calibrated", "PM2.5", "Daily",
                     start_date = as.Date("2026-04-01"))
  f12_expect_pm25_reference(plot)
})

test_that("TC-F12-002: the PM2.5 site plot labels the 24-hour reference", {
  sensors <- list(
    A = transform(f12_measurements(), datasourceId = "A", sourceId = "A"),
    B = transform(f12_measurements(), datasourceId = "B", sourceId = "B")
  )
  info <- data.frame(DeviceID = c("A", "B"), ShortCode = "TEST")
  build_plot <- f12_plotter_with_periods(generate_sitebase_scatter_plot_data)
  plot <- build_plot(sensors, info, "TEST", "calibrated", "PM2.5", "Site",
                     start_date = as.Date("2026-04-01"))
  f12_expect_pm25_reference(plot)
})

test_that("TC-F12-003: the hour-of-day plot keeps the reference and labels its period", {
  plot <- generate_diurnal_boxplot_data(f12_measurements(), "calibrated", "PM2.5", "Hour of day")
  f12_expect_pm25_reference(plot)
  no2_plot <- generate_diurnal_boxplot_data(f12_measurements(), "calibrated", "NO2",
                                           "Hour of day", type = "NO2")
  expect_null(no2_plot$labels$caption)
})

test_that("TC-F12-004: the day-of-week plot keeps the reference and labels its period", {
  build_plot <- f12_plotter_with_periods(generate_weekly_boxplot_data)
  plot <- build_plot(f12_measurements(), "calibrated", "PM2.5", "Day of week",
                     start_date = as.Date("2026-04-01"))
  f12_expect_pm25_reference(plot)
})

test_that("TC-F12-005: the NO2 analysis labels its raw and calibrated observations hourly", {
  template <- system.file("report-templates", "Analysis_TemplateNO2.Rmd", package = "CoAirSensor", mustWork = TRUE)
  testthat::skip_if_not(file.exists(template), "Source NO2 report template unavailable")
  template_env <- new.env()
  template_env$params <- list(debugTurnOn = TRUE)
  code <- knitr::purl(text = readLines(template, warn = FALSE), documentation = 0, quiet = TRUE,
                     envir = template_env)
  calls <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1L]], as.name("generate_descriptive_stats_table"))
  }, parse(text = code))
  expect_identical(vapply(calls, `[[`, character(1L), 3L), c("no2Conc1HourMean.raw", "no2Conc1HourMean.value"))
  expect_identical(vapply(calls, `[[`, character(1L), 4L), c("NO2 Raw, Hourly", "NO2 Calibrated, Hourly"))
})
