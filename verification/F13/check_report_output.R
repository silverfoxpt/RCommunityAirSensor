# Run against a temporary source copy and pass the directory containing pandoc.exe.
# Pass --knit-only to check the Markdown and figures without compiling LaTeX.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) %in% 2:3, dir.exists(arguments[[1L]]), dir.exists(arguments[[2L]]))
knit_only <- identical(arguments[3L], "--knit-only")
Sys.setenv(RSTUDIO_PANDOC = arguments[[2L]])
source_copy <- arguments[[1L]]
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
report$months <- function(n) lubridate::period(month = n)
report$days <- function(n) lubridate::period(day = n)
sys.source(file.path(source_copy, "R", "Analysis_HelperFunction.R"), envir = report)

monitor_info <- data.frame(DeviceID = c("TEST-A", "TEST-B"), ShortCode = "TEST",
                           Type = "Sensor", SiteName = c("North site", "South site"))
timestamps <- format(as.POSIXct("2026-04-02 07:00:00", tz = "UTC") + 3600 * (0:64),
                     "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
hourly <- list(
  `TEST-A` = data.frame(datasourceId = "TEST-A", startOfPeriod = timestamps,
                        no2Conc1HourMean.raw = 600, no2Conc1HourMean.value = c(500, rep(610, 64)),
                        pm2_5ConcMass1HourMean.value = c(500, rep(650, 64))),
  `TEST-B` = data.frame(datasourceId = "TEST-B", startOfPeriod = timestamps,
                        no2Conc1HourMean.raw = 601, no2Conc1HourMean.value = 20,
                        pm2_5ConcMass1HourMean.value = 15)
)
daily <- list(
  `TEST-A` = data.frame(datasourceId = "TEST-A", startOfPeriod = timestamps[1:2],
                        pm2_5ConcMass24HourMean.raw = c(500, 620), pm2_5ConcMass24HourMean.value = c(12, 640)),
  `TEST-B` = data.frame(datasourceId = "TEST-B", startOfPeriod = timestamps[1:2],
                        pm2_5ConcMass24HourMean.raw = c(10, 15), pm2_5ConcMass24HourMean.value = c(12, 16))
)
report_data <- list(CombinedDayNoRef = daily, CombinedDay = daily,
                    CombinedInfoNoRef = monitor_info, CombinedInfo = monitor_info,
                    CombinedHourNoPPARef = hourly, CombinedHourNoPPA = hourly,
                    CombinedInfoNoPPARef = monitor_info, CombinedInfoNoPPA = monitor_info,
                    CombinedHourNonPark = hourly, CombinedInfoNonPark = monitor_info,
                    CombinedHourNonParkNoPA = hourly, CombinedInfoNonParkNoPA = monitor_info)

output_dir <- tempfile("f13-rendered-reports-", tmpdir = source_copy)
dir.create(output_dir)
cat("Report files:", output_dir, "\n")
verify_pdf_text <- requireNamespace("pdftools", quietly = TRUE)
for (pollutant in c("PM2_5", "NO2")) {
  template_name <- paste0("Analysis_Template", pollutant, ".Rmd")
  template <- file.path(output_dir, template_name)
  file.copy(file.path(source_copy, "data-raw", template_name), template)
  output <- rmarkdown::render(template, envir = report, clean = FALSE, quiet = TRUE, run_pandoc = !knit_only,
                              output_format = rmarkdown::pdf_document(keep_tex = TRUE),
                              params = list(myData = report_data, title = pollutant,
                                            start_date = as.Date("2026-04-01"), debugTurnOn = TRUE))
  markdown <- if (knit_only) file.path(output_dir, basename(output)) else sub("[.]pdf$", ".knit.md", output)
  lines <- readLines(markdown, warn = FALSE)
  markdown_entries <- grep("^- 2026-04-", lines, value = TRUE)
  # PM2.5 has two daily paired entries plus 64 each in the hour/day-of-week plots.
  # NO2 has 130 raw and 64 calibrated entries in the paired plot, plus 64 in each hourly group plot.
  expected <- if (pollutant == "PM2_5") 130L else 322L
  stopifnot(length(markdown_entries) == expected)
  stopifnot(any(grepl(tail(timestamps, 1L), markdown_entries, fixed = TRUE)))
  cat(pollutant, "render:", basename(output), "| Markdown entries:", length(markdown_entries), "\n")
  if (verify_pdf_text && !knit_only) {
    pages <- pdftools::pdf_text(output)
    text <- paste(pages, collapse = "\n")
    stopifnot(grepl("Readings above 500", text, fixed = TRUE),
              grepl(tail(timestamps, 1L), text, fixed = TRUE))
    cat("PDF pages:", length(pages), "| warning and last timestamp found in PDF text\n")
  }
}
