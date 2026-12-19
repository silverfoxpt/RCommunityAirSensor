# REQ-F13-004: Only the calibrated series can use observations from reference monitors.
f13_reference_series <- function() {
  timestamps <- c("2026-04-02T07:00:00Z", "2026-04-03T07:00:00Z")
  list(
    SENSOR = data.frame(datasourceId = "SENSOR", startOfPeriod = timestamps,
                        raw = c(10, 20), calibrated = c(11, 21)),
    REF_A = data.frame(datasourceId = "REF_A", startOfPeriod = timestamps,
                       raw = c(880, 881), calibrated = c(31, 33)),
    REF_B = data.frame(datasourceId = "REF_B", startOfPeriod = timestamps, calibrated = c(72, 22))
  )
}

f13_reference_metadata <- function() {
  data.frame(
    DeviceID = c("SENSOR", "REF_A", "REF_B"), ShortCode = "SITE",
    Type = c("Clarity", "Reference", "Reference"), Subtype = c("Co-located", "Reference", "Reference"),
    SiteName = c("Co-located sensor", "Reference A", "Reference B")
  )
}

test_that("TC-F13-017: paired boxplots use calibrated reference values and retain sensor raw values", {
  plot <- generate_double_box_plot(f13_reference_series(), "raw", "calibrated", "PM2.5", "Paired",
                                   f13_reference_metadata(), "Raw", "Calibrated", type = "PM25")
  expect_identical(plot$data$y_value[plot$data$variable == "raw"], c(10, 20))
  expect_identical(plot$data$y_value[plot$data$datasourceId == "REF_A"], c(31, 33))
  expect_identical(plot$data$y_value[plot$data$datasourceId == "REF_B"], c(72, 22))
  expect_equal(nrow(ggplot2::ggplot_build(plot)$data[[1L]]), 4)
  expect_match(attr(plot, "analysis_cutoff_details"), "Calibrated, 72", fixed = TRUE)
  expect_no_match(attr(plot, "analysis_cutoff_details"), "880|881")

  references <- f13_reference_series()[c("REF_A", "REF_B")]
  only_reference <- generate_double_box_plot(references, "raw", "calibrated", "PM2.5", "Paired",
                                             f13_reference_metadata()[-1L, ], "Raw", "Calibrated", type = "PM25")
  fill <- ggplot2::ggplot_build(only_reference)$plot$scales$get_scales("fill")
  expect_identical(as.character(fill$get_labels()), "Calibrated")
})

test_that("TC-F13-018: an individual reference plot can take just the calibrated field", {
  plot <- generate_scatter_plot_data(f13_reference_series()$REF_B, NULL, "calibrated", "PM2.5", "Reference",
                                      start_date = as.Date("2026-04-01"))
  displayed <- plot$data[!is.na(plot$data$y_value), ]
  expect_identical(unique(displayed$variable), "calibrated")
  expect_identical(displayed$y_value, c(72, 22))
  color <- ggplot2::ggplot_build(plot)$plot$scales$get_scales("colour")
  expect_identical(as.character(color$get_labels()), "Calibrated Values")
})

test_that("TC-F13-019: both templates keep references out of raw statistics and plots", {
  info <- f13_reference_metadata()
  for (pollutant in c("PM2_5", "NO2")) {
    template <- system.file("report-templates", paste0("Analysis_Template", pollutant, ".Rmd"),
                            package = "CoAirSensor", mustWork = TRUE)
    testthat::skip_if_not(file.exists(template), "Source analysis templates unavailable")
    lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
    note <- grep("Reference monitors contribute only to calibrated tables and plot series", lines, fixed = TRUE)
    expect_length(note, 1L)
    expect_lt(note, grep("^## 1\\.1", lines)[1L])

    data_for_field <- function(field) {
      lapply(f13_reference_series(), function(values) {
        names(values) <- sub("^raw$", paste0(field, ".raw"), names(values))
        names(values) <- sub("^calibrated$", paste0(field, ".value"), names(values))
        values
      })
    }
    day <- data_for_field(if (pollutant == "PM2_5") "pm2_5ConcMass24HourMean" else "no2Conc24HourMean")
    hour <- data_for_field("no2Conc1HourMean")
    report_data <- duplicate_data(list(
      Day = day["SENSOR"], Hour = hour["SENSOR"], Info = info[1L, ],
      PurpleAirDay = list(), PurpleAirHour = list(), PurpleAirInfo = info[0L, ],
      DayReference = day[-1L], HourReference = hour[-1L], ReferenceInfo = info[-1L, ]
    ))
    report <- new.env()
    report$params <- list(myData = report_data, timezone = "UTC", start_date = as.Date("2026-04-01"), debugTurnOn = TRUE)
    # Build the real plots in these chunks without printing their figures in the test runner.
    report$PrintGraphsTwoColumns <- function(...) invisible(NULL)
    code <- function(start, end) {
      text <- lines[seq.int(start, end)]
      parse(text = knitr::purl(text = text, documentation = 0, quiet = TRUE, envir = report))
    }

    stats_code <- code(grep("^## 1\\.1", lines), grep("^## 1\\.3", lines) - 1L)
    stats_calls <- Filter(function(expr) is.call(expr) && identical(expr[[1L]], quote(generate_descriptive_stats_table)), stats_code)
    tables <- lapply(stats_calls, eval, envir = report)
    expect_identical(tables[[1L]]$body$dataset$Datasource, "SENSOR")
    expect_setequal(tables[[2L]]$body$dataset$Datasource, info$DeviceID)

    eval(code(grep("^## 1\\.3", lines), grep("^# 2\\.", lines) - 1L), report)
    expect_identical(as.character(report$plot$data$datasourceId[grepl("[.]raw$", report$plot$data$variable)]), rep("SENSOR", 2L))
    expect_no_match(attr(report$plot, "analysis_cutoff_details"), "880|881")

    eval(code(grep("^## 3\\.1", lines), grep("^## 3\\.2", lines) - 1L), report)
    for (plot in report$trends_graph) {
      observed <- plot$data[!is.na(plot$data$y_value), , drop = FALSE]
      if (all(observed$datasourceId == "SENSOR")) {
        expect_true(any(grepl("[.]raw$", observed$variable)))
      } else {
        expect_true(all(grepl("[.]value$", observed$variable)))
      }
    }
    expect_length(report$trends_graph, 3L)
  }
})

test_that("TC-F13-020: reports with only calibrated data can print an empty raw table", {
  info <- f13_reference_metadata()
  table <- generate_descriptive_stats_table(list(), "raw", "Raw", info[0L, ])
  expect_s3_class(table, "flextable")
  expect_equal(nrow(table$body$dataset), 0L)
})
