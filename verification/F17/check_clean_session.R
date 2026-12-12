# Run each mode in a fresh Rscript --vanilla process with the installed package's temporary library.
# The fixed-version modes also run with --default-packages=NULL.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 2L, dir.exists(arguments[[1L]]))
mode <- match.arg(arguments[[2L]], c("qualtrics", "qualtrics-loaded", "qualtrics-fixed", "archives", "standard-library"))
library(CoAirSensor, lib.loc = arguments[[1L]])

cat("Runtime:", R.version.string, "\n")
cat("Mode:", mode, "\n")
cat("Search path:", paste(search(), collapse = ", "), "\n")
cat("lubridate namespace at package load:", "lubridate" %in% loadedNamespaces(), "\n")
stopifnot(!"lubridate" %in% loadedNamespaces(), !"package:lubridate" %in% search())

if (mode == "standard-library") {
  stopifnot(!any(c("package:utils", "package:stats") %in% search()))
  output <- tempfile("f17-csv-")
  filename <- create_csv_with_columns("DeviceID,Reading", output)
  stopifnot(identical(readLines(filename), '"DeviceID","Reading"'))

  question <- create_multiple_choice_body(c("Yes", "No"), "Synthetic question")
  stopifnot(identical(question$Choices, list(`1` = list(Display = "Yes"), `2` = list(Display = "No"))))

  readings <- list(`D-1` = data.frame(value = c(10, 20, 30)))
  info <- data.frame(DeviceID = "D-1", ShortCode = "TEST", Type = "Sensor")
  summary_table <- generate_descriptive_stats_table(readings, "value", "PM2.5", info)$body$dataset
  stopifnot(summary_table[["25th Quantile"]] == 15, summary_table$Median == 20,
            summary_table[["75th Quantile"]] == 25)
  stopifnot(!any(c("package:utils", "package:stats") %in% search()))
  cat("CSV header, survey choices, and PM2.5 quartiles passed without attaching stats or utils.\n")
} else if (mode == "archives") {
  output <- tempfile("f17-archives-")
  dir.create(output)
  date <- as.Date("2026-05-01")
  readings <- data.frame(datasourceId = "REF-test", value = 10)

  save_clarity_aq_to_csv("DTEST", readings, "Owner", "SITE", "Hourly", output, date)
  save_clarity_aq_reference_to_csv(readings, "Hourly", output, date)
  save_aq_to_csv("123456", readings, "Owner", "SITE", "Hourly", output, date)

  filenames <- list.files(output)
  stopifnot(setequal(filenames, c(
    "20260401-20260430_CN_DTEST-Owner_SITE_Hourly.csv",
    "260401-260430_REF-test_Hourly.csv",
    "20260401-20260430_PA_123456-Owner_SITE_Hourly_PM25-atm-alt-T-H.csv"
  )))
  cat("Archive files:", paste(filenames, collapse = ", "), "\n")
  cat("lubridate namespace after exports:", "lubridate" %in% loadedNamespaces(), "\n")
  stopifnot("lubridate" %in% loadedNamespaces(), !"package:lubridate" %in% search())
} else {
  check_distribution <- function(preload) {
    calls <- 0L
    httr <- loadNamespace("httr2")
    original <- mget(c("req_perform", "resp_body_json"), httr)
    replace <- function(name, value) {
      unlockBinding(name, httr)
      assign(name, value, envir = httr)
      lockBinding(name, httr)
    }
    on.exit({
      replace("req_perform", original$req_perform)
      replace("resp_body_json", original$resp_body_json)
    })
    replace("req_perform", function(req) {
      calls <<- calls + 1L
      cat("Captured offline request:", req$method, req$url, "\n")
      list(result = list(id = "distribution-test"))
    })
    replace("resp_body_json", identity)

    stopifnot(!"lubridate" %in% loadedNamespaces())
    if (preload) loadNamespace("lubridate")
    stopifnot(!"package:lubridate" %in% search())
    cat("lubridate namespace at distribution:", "lubridate" %in% loadedNamespaces(), "\n")
    cat("Unqualified months resolves to base:",
        identical(get("months", envir = asNamespace("CoAirSensor")), base::months), "\n")

    result <- tryCatch(
      distribute_qualtrics_survey("dummy-token", "LIB-test", "MSG-test", "LIST-test", "Test",
                                  "SURVEY-test", base_url = "https://qualtrics.example.test"),
      error = identity
    )
    if (inherits(result, "error")) cat("Distribution error:", conditionMessage(result), "\n")
    cat("Offline requests:", calls, "\n")
    if (preload || mode == "qualtrics-fixed") {
      stopifnot(identical(result$result$id, "distribution-test"), calls == 1L)
      stopifnot(!"package:lubridate" %in% search())
    } else {
      stopifnot(inherits(result, "error"), grepl("months", conditionMessage(result), fixed = TRUE), calls == 0L)
    }
  }
  check_distribution(mode == "qualtrics-loaded")
}
