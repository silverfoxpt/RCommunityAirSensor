# REQ-F13-001: Retain 500 in tables, and list readings strictly above 500 with their times.
f13_observations <- function() {
  data.frame(
    startOfPeriod = c("2026-04-02T07:00:00Z", "2026-04-02T08:00:00Z", "2026-04-02T09:00:00Z"),
    datasourceId = "TEST-A", sourceId = "TEST-A",
    raw = c(610, 500, NA_real_), calibrated = c(10, 500.01, 12)
  )
}

test_that("TC-F13-001: the cutoff still includes 500 in the table", {
  table <- generate_descriptive_stats_table(
    list("TEST-A" = data.frame(raw = c(0, 10, 20, NA_real_, 500, 500.01, 610))), "raw", "Raw",
    data.frame(DeviceID = "TEST-A", ShortCode = "TEST", Type = "Sensor")
  )
  expect_equal(table$body$dataset$Count, 4)
  expect_equal(table$body$dataset$Minimum, 0)
  expect_equal(table$body$dataset$Median, 15)
  expect_equal(table$body$dataset$Maximum, 500)
})

test_that("TC-F13-002: daily device and site plots identify readings with their original times", {
  input <- f13_observations()
  day <- as.Date("2026-04-01")
  site_info <- data.frame(DeviceID = c("TEST-A", "TEST-B"), ShortCode = "TEST")
  daily <- generate_scatter_plot_data(input, "raw", "calibrated", "PM2.5", "Daily",
                                      start_date = day, timezone = "UTC")
  site <- generate_sitebase_scatter_plot_data(
    list("TEST-A" = input, "TEST-B" = transform(input, datasourceId = "TEST-B", calibrated = 20)),
    site_info, "TEST", "calibrated", "PM2.5", "Site", start_date = day, timezone = "UTC"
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

test_that("TC-F13-003: hourly plot groups distinguish the table cutoff from the plot maximum", {
  input <- f13_observations()
  diurnal <- generate_diurnal_boxplot_data(input, "calibrated", "NO2", "Hourly", type = "NO2", timezone = "UTC")
  weekly <- generate_weekly_boxplot_data(
    input, "calibrated", "NO2", "Weekly", type = "NO2", start_date = as.Date("2026-04-01"), timezone = "UTC"
  )
  for (plot in list(diurnal, weekly)) {
    expect_match(plot$labels$caption, "Warning: 1 reading above 500", fixed = TRUE)
    expect_match(attr(plot, "analysis_cutoff_details"), "2026-04-02T08:00:00Z.*500.01 ppb")
  }

  input$calibrated <- c(500, NA_real_, -1)
  at_cutoff <- generate_diurnal_boxplot_data(input, "calibrated", "NO2", "Hourly", type = "NO2", timezone = "UTC")
  expect_match(at_cutoff$labels$caption, "Warning: 1 reading above 60", fixed = TRUE)
  expect_no_match(at_cutoff$labels$caption, "above 500", fixed = TRUE)
  details <- attr(at_cutoff, "analysis_cutoff_details")
  expect_match(details, "2026-04-02T07:00:00Z.*500 ppb")
  expect_no_match(details, "Readings above 500", fixed = TRUE)
})

test_that("TC-F13-004: both templates print the paired boxplot warning list below the figure", {
  info <- data.frame(DeviceID = "TEST-A", ShortCode = "TEST", Type = "Sensor")

  for (pollutant in c("PM2_5", "NO2")) {
    template <- system.file("report-templates", paste0("Analysis_Template", pollutant, ".Rmd"),
                            package = "CoAirSensor", mustWork = TRUE)
    testthat::skip_if_not(file.exists(template), "Source analysis templates unavailable")
    lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
    section <- grep("^## 1\\.3\\.", lines)
    chunk_start <- section + 1L
    chunk_end <- which(seq_along(lines) > chunk_start & lines == "```")[1L]

    data_env <- new.env()
    input <- f13_observations()
    input$calibrated[3L] <- 63
    measurement <- if (pollutant == "PM2_5") "pm2_5ConcMass24HourMean" else "no2Conc1HourMean"
    names(input)[match(c("raw", "calibrated"), names(input))] <- paste0(measurement, c(".raw", ".value"))
    data_env$params <- list(debugTurnOn = TRUE, timezone = "UTC", myData = list(
      CombinedDay = list("TEST-A" = input), CombinedInfo = info,
      CombinedHourNoPPA = list("TEST-A" = input), CombinedInfoNoPPA = info
    ))
    fig_dir <- withr::local_tempdir()
    options <- knitr::opts_chunk$get()
    withr::defer(knitr::opts_chunk$restore(options))
    knitr::opts_chunk$set(fig.path = paste0(fig_dir, "/"))
    output <- knitr::knit(text = lines[chunk_start:chunk_end], quiet = TRUE, envir = data_env)
    expect_no_match(output, "Ignoring unknown labels", fixed = TRUE)
    expect_match(output, "(?s)!\\[.*\\.png\\).*Readings above 60", perl = TRUE)
    expect_match(output, "2026-04-02T09:00:00Z.*Calibrated.*63")
    expect_match(output, "(?s)!\\[.*\\.png\\).*Readings above 500", perl = TRUE)
    expect_match(output, "2026-04-02T07:00:00Z.*Raw.*610")
    expect_match(output, "2026-04-02T08:00:00Z.*Calibrated.*500.01")
  }
})

test_that("TC-F13-005: a two-column figure prints the lists for both displayed graphs", {
  left <- f13_observations()
  right <- transform(left, datasourceId = "TEST-B", calibrated = c(725, 10, 15))
  plots <- list(
    generate_diurnal_boxplot_data(left, "calibrated", "PM2.5", "Left plot", timezone = "UTC"),
    NULL,
    generate_diurnal_boxplot_data(right, "calibrated", "NO2", "Right plot", type = "NO2", timezone = "UTC")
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

f13_plot_range_input <- function(spacing) {
  dates <- seq.Date(as.Date("2026-04-06"), by = spacing, length.out = 4L)
  data.frame(startOfPeriod = paste0(dates, "T07:00:00Z"), datasourceId = "TEST-A",
             raw = c(10, 20, 60, 90), calibrated = c(20, 30, 60, 600))
}

test_that("TC-F13-007: the hour-of-day plot keeps statistics above the display maximum", {
  input <- f13_plot_range_input("day")
  plot <- generate_diurnal_boxplot_data(input, "raw", "PM2.5", "Hourly", type = "PM25", timezone = "UTC")
  expect_null(plot$labels$colour)
  layers <- ggplot2::ggplot_build(plot)
  expect_equal(layers$data[[5L]]$middle, 40)
  expect_equal(layers$data[[6L]]$y, 45)
  expect_equal(layers$layout$panel_params[[1L]]$y.range, c(0, 60))
  expect_match(plot$labels$caption, "Warning: 1 reading above 60", fixed = TRUE)
  details <- attr(plot, "analysis_cutoff_details")
  expect_match(details, "2026-04-09T07:00:00Z.*90")
  expect_no_match(details, "2026-04-08T07:00:00Z", fixed = TRUE)

  input$raw[4L] <- NA_real_
  at_or_below <- generate_diurnal_boxplot_data(input, "raw", "NO2", "Hourly", type = "NO2")
  expect_null(at_or_below$labels$caption)
  expect_null(attr(at_or_below, "analysis_cutoff_details"))
})

test_that("TC-F13-008: the day-of-week plot retains out-of-range readings in its statistics", {
  input <- f13_plot_range_input("week")
  plot <- generate_weekly_boxplot_data(
    input, "raw", "NO2", "Weekly", type = "NO2", start_date = as.Date("2026-04-01"), timezone = "UTC"
  )
  expect_null(plot$labels$colour)
  layers <- ggplot2::ggplot_build(plot)
  expect_equal(layers$data[[5L]]$middle, 40)
  expect_equal(layers$data[[6L]]$y, 45)
  expect_equal(layers$layout$panel_params[[1L]]$y.range, c(0, 60))
  expect_match(attr(plot, "analysis_cutoff_details"), "2026-04-27T07:00:00Z.*90 ppb")
})

test_that("TC-F13-009: paired boxplots use both full series and list each high reading once", {
  plot <- generate_double_box_plot(
    list("TEST-A" = f13_plot_range_input("day")), "raw", "calibrated", "PM2.5", "Paired",
    data.frame(DeviceID = "TEST-A", ShortCode = "TEST", Type = "Sensor"), "Raw", "Calibrated",
    type = "PM25", timezone = "UTC"
  )
  layers <- ggplot2::ggplot_build(plot)
  fill <- layers$plot$scales$get_scales("fill")
  expect_identical(plot$labels$fill, "Legend")
  expect_setequal(fill$get_labels(), c("Raw", "Calibrated"))
  expect_equal(sort(layers$data[[1L]]$middle), c(40, 45))
  expect_equal(layers$layout$panel_params[[1L]]$y.range, c(0, 60))
  details <- attr(plot, "analysis_cutoff_details")
  expect_match(details, "2026-04-09T07:00:00Z.*Raw.*90")
  expect_match(details, "2026-04-09T07:00:00Z.*Calibrated.*600")
  expect_length(grep("^- 2026-04-09T07:00:00Z", strsplit(details, "\n", fixed = TRUE)[[1L]]), 2L)
})
