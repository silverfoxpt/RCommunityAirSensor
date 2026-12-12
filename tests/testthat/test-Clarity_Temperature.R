# REQ-F05-001: retain Clarity Celsius values; 140 F is exactly 60 C.
# Expected spike values are specified directly, independently of production code.
f05_measurements <- function(values, metric = "temperatureInternal1HourMean.raw") {
  timestamps <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC") +
    (seq_along(values) - 1) * 3600
  measurements <- data.frame(
    startOfPeriod = format(timestamps, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  measurements[[metric]] <- values
  measurements
}

f05_screen <- function(measurements, metric, ...) {
  test_sensor_malfunction_result_report_clarity(
    measurements, "startOfPeriod", metric,
    "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z", ...
  )
}

f05_temperature_plot <- function(measurements) {
  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd", package = "CoAirSensor", mustWork = TRUE)
  # Installed/check layouts may omit repository source templates (F-18).
  testthat::skip_if_not(file.exists(template), "Source Clarity report template unavailable")
  template_environment <- new.env(parent = environment())
  template_environment$`%>%` <- magrittr::`%>%`
  template_environment$element_text <- ggplot2::element_text
  template_environment$convert_to_time <- convert_to_time
  template_environment$params <- list(
    debugTurnOn = TRUE,
    timezone = "Etc/GMT+5",
    myData = list(RecentSensorData = list(SYNTHETIC = measurements))
  )
  # Extract actual template code without rendering or running unrelated chunks.
  script <- knitr::purl(text = readLines(template, warn = FALSE), documentation = 0,
                       quiet = TRUE, envir = template_environment)
  expressions <- parse(text = script)
  for (name in c("get_lineplot_info", "generate_scatter_plot_data", "tempGraph")) {
    assignment <- Filter(function(expression) {
      is.call(expression) && identical(expression[[1]], as.name("<-")) &&
        identical(expression[[2]], as.name(name))
    }, expressions)
    if (length(assignment) != 1L) stop("Expected one template assignment for ", name)
    eval(assignment[[1]], envir = template_environment)
  }
  template_environment$tempGraph[[1]]
}

test_that("TC-F05-001: Clarity raw and value temperatures use a strict 60 C cutoff", {
  for (metric in c("temperatureInternal1HourMean.raw", "temperatureInternal1HourMean.value")) {
    measurements <- f05_measurements(c(-5, 25, 59.9, 60, 60.1, 70, NA_real_), metric)
    original <- measurements
    result <- f05_screen(measurements, metric)
    expect_identical(result$spikes$value, c(60.1, 70), info = metric)
    expect_identical(measurements, original)
  }
})

test_that("TC-F05-002: explicit temperature thresholds use Celsius without conversion", {
  metric <- "temperatureInternal1HourMean.raw"
  measurements <- f05_measurements(c(49.9, 50, 50.1, 60), metric)
  result <- f05_screen(measurements, metric, temperature_threshold = 50)
  expect_identical(result$spikes$value, c(50.1, 60))
})

test_that("TC-F05-003: Celsius correction preserves pollutant spike thresholds", {
  for (metric in c("pm2_5ConcMass1HourMean.value", "no2Conc1HourMean.value")) {
    result <- f05_screen(f05_measurements(c(99.9, 100, 100.1), metric), metric)
    expect_identical(result$spikes$value, 100.1, info = metric)
  }
})

test_that("TC-F05-004: actual report graph labels Celsius and retains all temperature values", {
  # Unusual readings remain visible for review, including negative and high values.
  values <- c(-5, 25, 60, 70, 160)
  measurements <- f05_measurements(values)
  plot <- f05_temperature_plot(measurements)
  expect_identical(plot$labels$y, expression("Temperature (" * degree * "C)"))
  expect_identical(plot$data$y_value, values)
  expect_identical(ggplot2::ggplot_build(plot)$data[[1]]$y, values)
})
