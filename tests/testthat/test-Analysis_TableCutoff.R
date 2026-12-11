# REQ-F13-001: Retain 500 in tables, and list readings strictly above 500 with their times.
f13_observations <- function() {
  data.frame(
    startOfPeriod = c("2026-04-02T07:00:00Z", "2026-04-02T08:00:00Z", "2026-04-02T09:00:00Z"),
    datasourceId = "TEST-A", sourceId = "TEST-A",
    raw = c(610, 500, NA_real_), calibrated = c(10, 500.01, 12)
  )
}

f13_with_periods <- function(plotter) {
  mockery::stub(plotter, "months", function(n) lubridate::period(month = n))
  mockery::stub(plotter, "days", function(n) lubridate::period(day = n))
  plotter
}

test_that("TC-F13-001: the cutoff still includes 500 in the table", {
  table <- generate_descriptive_stats_table(
    list("TEST-A" = data.frame(raw = c(10, 500, 500.01, 610, NA_real_))), "raw", "Raw",
    data.frame(DeviceID = "TEST-A", ShortCode = "TEST", Type = "Sensor")
  )
  expect_equal(table$body$dataset$Count, 2)
  expect_equal(table$body$dataset$Median, 255)
  expect_equal(table$body$dataset$Maximum, 500)
})

test_that("TC-F13-002: daily device and site plots identify readings with their original times", {
  input <- f13_observations()
  day <- as.Date("2026-04-01")
  site_info <- data.frame(DeviceID = c("TEST-A", "TEST-B"), ShortCode = "TEST")
  daily <- f13_with_periods(generate_scatter_plot_data)(input, "raw", "calibrated", "PM2.5", "Daily",
                                                         start_date = day)
  site <- f13_with_periods(generate_sitebase_scatter_plot_data)(
    list("TEST-A" = input, "TEST-B" = transform(input, datasourceId = "TEST-B", calibrated = 20)),
    site_info, "TEST", "calibrated", "PM2.5", "Site", start_date = day
  )

  expect_match(daily$labels$caption, "Warning: 2 readings above 500", fixed = TRUE)
  expect_match(daily$labels$caption, "Shown for reference only.", fixed = TRUE)
  details <- attr(daily, "analysis_cutoff_details")
  expect_match(details, "2026-04-02T07:00:00Z.*Raw.*610")
  expect_match(details, "2026-04-02T08:00:00Z.*Calibrated.*500.01")
  expect_no_match(details, "2026-04-02T09:00:00Z", fixed = TRUE)
  expect_match(attr(site, "analysis_cutoff_details"), "2026-04-02T08:00:00Z.*TEST-A.*500.01")
  expect_no_match(attr(site, "analysis_cutoff_details"), "TEST-B", fixed = TRUE)
})

test_that("TC-F13-003: hourly plot groups disclose above-cutoff readings only", {
  input <- f13_observations()
  diurnal <- generate_diurnal_boxplot_data(input, "calibrated", "NO2", "Hourly", type = "NO2")
  weekly <- f13_with_periods(generate_weekly_boxplot_data)(
    input, "calibrated", "NO2", "Weekly", type = "NO2", start_date = as.Date("2026-04-01")
  )
  for (plot in list(diurnal, weekly)) {
    expect_match(plot$labels$caption, "Warning: 1 reading above 500", fixed = TRUE)
    expect_match(attr(plot, "analysis_cutoff_details"), "2026-04-02T08:00:00Z.*500.01 ppb")
  }

  input$calibrated <- c(500, NA_real_, -1)
  at_or_below <- generate_diurnal_boxplot_data(input, "calibrated", "NO2", "Hourly", type = "NO2")
  expect_null(at_or_below$labels$caption)
  expect_null(attr(at_or_below, "analysis_cutoff_details"))
})

test_that("TC-F13-004: both templates print the paired boxplot warning list below the figure", {
  info <- data.frame(DeviceID = "TEST-A", ShortCode = "TEST", Type = "Sensor")

  for (pollutant in c("PM2_5", "NO2")) {
    template <- testthat::test_path("..", "..", "data-raw", paste0("Analysis_Template", pollutant, ".Rmd"))
    testthat::skip_if_not(file.exists(template), "Source analysis templates unavailable")
    lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
    section <- grep("^## 1\\.3\\.", lines)
    chunk_start <- section + 1L
    chunk_end <- which(seq_along(lines) > chunk_start & lines == "```")[1L]

    data_env <- new.env()
    input <- f13_observations()
    measurement <- if (pollutant == "PM2_5") "pm2_5ConcMass24HourMean" else "no2Conc1HourMean"
    names(input)[match(c("raw", "calibrated"), names(input))] <- paste0(measurement, c(".raw", ".value"))
    data_env$params <- list(debugTurnOn = TRUE, myData = list(
      CombinedDay = list("TEST-A" = input), CombinedInfo = info,
      CombinedHourNoPPA = list("TEST-A" = input), CombinedInfoNoPPA = info
    ))
    fig_dir <- withr::local_tempdir()
    options <- knitr::opts_chunk$get()
    withr::defer(knitr::opts_chunk$restore(options))
    knitr::opts_chunk$set(fig.path = paste0(fig_dir, "/"))
    output <- knitr::knit(text = lines[chunk_start:chunk_end], quiet = TRUE, envir = data_env)
    expect_match(output, "(?s)!\\[.*\\.png\\).*Readings above 500", perl = TRUE)
    expect_match(output, "2026-04-02T07:00:00Z.*Raw.*610")
    expect_match(output, "2026-04-02T08:00:00Z.*Calibrated.*500.01")
  }
})

test_that("TC-F13-005: a two-column figure prints the lists for both displayed graphs", {
  left <- f13_observations()
  right <- transform(left, datasourceId = "TEST-B", calibrated = c(725, 10, 15))
  plots <- list(
    generate_diurnal_boxplot_data(left, "calibrated", "PM2.5", "Left plot"),
    NULL,
    generate_diurnal_boxplot_data(right, "calibrated", "NO2", "Right plot", type = "NO2")
  )
  grDevices::pdf(file.path(withr::local_tempdir(), "paired-plots.pdf"), width = 10, height = 3)
  withr::defer(grDevices::dev.off())
  output <- paste(capture.output(PrintGraphsTwoColumns(plots, show_cutoff_details = TRUE)), collapse = "\n")
  expect_match(output, "Readings above 500 in Left plot", fixed = TRUE)
  expect_match(output, "2026-04-02T08:00:00Z.*TEST-A.*500.01")
  expect_match(output, "Readings above 500 in Right plot", fixed = TRUE)
  expect_match(output, "2026-04-02T07:00:00Z.*TEST-B.*725 ppb")
})

test_that("TC-F13-006: a table with no eligible readings can precede the warning figure", {
  table <- generate_descriptive_stats_table(
    list("TEST-A" = data.frame(raw = c(501, 600))), "raw", "Raw",
    data.frame(DeviceID = "TEST-A", ShortCode = "TEST", Type = "Sensor")
  )
  expect_equal(table$body$dataset$Count, 0)
  expect_true(all(is.na(table$body$dataset[c("Minimum", "Median", "Maximum")])))
})
