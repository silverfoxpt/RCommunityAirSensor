# Run against a temporary source copy and pass the directory containing pandoc.exe.
# Pass --knit-only to check the Markdown and figures without compiling LaTeX.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) %in% 2:3, dir.exists(arguments[[1L]]), dir.exists(arguments[[2L]]))
knit_only <- identical(arguments[3L], "--knit-only")
Sys.setenv(RSTUDIO_PANDOC = arguments[[2L]])
source_copy <- arguments[[1L]]
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
sys.source(file.path(source_copy, "R", "Helper_Time.R"), envir = report)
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
                        pm2_5ConcMass24HourMean.raw = c(500, 620), pm2_5ConcMass24HourMean.value = c(78, 640)),
  `TEST-B` = data.frame(datasourceId = "TEST-B", startOfPeriod = timestamps[1:2],
                        pm2_5ConcMass24HourMean.raw = c(10, 15), pm2_5ConcMass24HourMean.value = c(12, 16))
)
refs <- data.frame(DeviceID = c("REF-A", "REF-B"), ShortCode = "TEST", Type = "Reference",
                   Subtype = "Reference", SiteName = c("Reference A", "Reference B"))
report_info <- dplyr::bind_rows(monitor_info, refs)
reference_days <- list(
  `REF-A` = data.frame(datasourceId = "REF-A", startOfPeriod = timestamps[1:2],
                       pm2_5ConcMass24HourMean.raw = 990, pm2_5ConcMass24HourMean.value = 24,
                       no2Conc24HourMean.raw = 990, no2Conc24HourMean.value = 26),
  `REF-B` = data.frame(datasourceId = "REF-B", startOfPeriod = timestamps[1:2],
                       pm2_5ConcMass24HourMean.value = 20, no2Conc24HourMean.value = 22)
)
reference_hours <- list(
  `REF-A` = data.frame(datasourceId = "REF-A", startOfPeriod = timestamps, no2Conc1HourMean.raw = 990,
                       no2Conc1HourMean.value = 23),
  `REF-B` = data.frame(datasourceId = "REF-B", startOfPeriod = timestamps, no2Conc1HourMean.value = 21)
)
report_data <- list(CombinedDayNoRef = daily, CombinedDay = c(daily, reference_days),
                    CombinedInfoNoRef = monitor_info, CombinedInfo = report_info,
                    CombinedHourNoPPARef = hourly, CombinedHourNoPPA = c(hourly, reference_hours),
                    CombinedInfoNoPPARef = monitor_info, CombinedInfoNoPPA = report_info,
                    CombinedDayRefCo = reference_days, CombinedInfoRefCo = refs,
                    CombinedDayRefCoNoPA = reference_days, CombinedInfoRefCoNoPA = refs,
                    CombinedHourNonPark = hourly, CombinedInfoNonPark = monitor_info,
                    CombinedHourNonParkNoPA = hourly, CombinedInfoNonParkNoPA = monitor_info)

output_dir <- tempfile("f13-rendered-reports-", tmpdir = source_copy)
dir.create(output_dir)
template_dir <- file.path(source_copy, "inst", "report-templates")
if (!dir.exists(template_dir)) template_dir <- file.path(source_copy, "data-raw")
cat("Report files:", output_dir, "\n")
verify_pdf_text <- requireNamespace("pdftools", quietly = TRUE)
for (pollutant in c("PM2_5", "NO2")) {
  template_name <- paste0("Analysis_Template", pollutant, ".Rmd")
  template <- file.path(output_dir, template_name)
  file.copy(file.path(template_dir, template_name), template)
  output <- rmarkdown::render(template, envir = report, clean = FALSE, quiet = TRUE, run_pandoc = !knit_only,
                              output_format = rmarkdown::pdf_document(keep_tex = TRUE),
                              params = list(myData = report_data, title = pollutant,
                                            start_date = as.Date("2026-04-01"), debugTurnOn = TRUE,
                                            timezone = "America/New_York"))
  markdown <- if (knit_only) file.path(output_dir, basename(output)) else sub("[.]pdf$", ".knit.md", output)
  lines <- readLines(markdown, warn = FALSE)
  stopifnot(!any(grepl("Ignoring unknown labels", lines, fixed = TRUE)))
  markdown_entries <- grep("^- 2026-04-", lines, value = TRUE)
  # PM2.5 has four daily paired entries plus 65 in each hourly group plot.
  # NO2 has 130 raw and 65 calibrated paired entries, plus 65 in each hourly group plot.
  expected <- if (pollutant == "PM2_5") 134L else 325L
  stopifnot(length(markdown_entries) == expected)
  last_local_timestamp <- "2026-04-04T19:00:00-04:00"
  stopifnot(any(grepl(last_local_timestamp, markdown_entries, fixed = TRUE)))
  stopifnot(any(grepl("Readings above 60", lines, fixed = TRUE)),
            any(grepl("Readings above 500", lines, fixed = TRUE)))
  stopifnot(any(grepl("Reference monitors contribute only to calibrated tables and plot series", lines, fixed = TRUE)),
            !any(grepl("Raw, 990", markdown_entries, fixed = TRUE)))
  cat(pollutant, "render:", basename(output), "| Markdown entries:", length(markdown_entries), "\n")
  if (verify_pdf_text && !knit_only) {
    pages <- pdftools::pdf_text(output)
    text <- paste(pages, collapse = "\n")
    stopifnot(grepl("Readings above 500", text, fixed = TRUE),
              grepl(last_local_timestamp, text, fixed = TRUE))
    cat("PDF pages:", length(pages), "| warning and last timestamp found in PDF text\n")
  }
}
