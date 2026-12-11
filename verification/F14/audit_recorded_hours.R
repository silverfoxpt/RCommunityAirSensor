# Read repository fixtures only. Run from the repository root with Rscript --vanilla.
fixture_root <- "tests/testthat/fixtures"
month_start <- as.numeric(as.POSIXct("2026-04-01", tz = "UTC"))
month_end <- as.numeric(as.POSIXct("2026-05-01", tz = "UTC"))
clarity_files <- list.files(file.path(fixture_root, "amazons3", "historical"),
                            pattern = "[.]csv$", full.names = TRUE, recursive = TRUE)
purpleair_files <- list.files(file.path(fixture_root, "api.purpleair.com"),
                              pattern = "^history-.*[.]json$", full.names = TRUE, recursive = TRUE)
stopifnot(length(clarity_files) > 0L, length(purpleair_files) > 0L)

summarize_times <- function(provider, frequency, subject, time) {
  stopifnot(length(subject) == length(time), !anyNA(subject), !anyNA(time))
  data.frame(provider, frequency, rows = length(time),
             repeat_rows = sum(duplicated(data.frame(subject, time))),
             outside_april = sum(time < month_start | time >= month_end),
             off_hour_grid = sum(time %% 3600 != 0))
}

clarity <- lapply(clarity_files, function(path) {
  rows <- read.csv(path, colClasses = "character")
  data.frame(
    datasource = rows$datasourceId,
    reference = grepl("^R", rows$sourceId),
    frequency = rows$outputFrequency,
    time = as.numeric(lubridate::ymd_hms(rows$startOfPeriod, tz = "UTC"))
  )
})
clarity_summary <- lapply(clarity, function(rows) {
  summarize_times("Clarity", unique(rows$frequency), rows$datasource, rows$time)
})

purpleair_summary <- lapply(purpleair_files, function(path) {
  payload <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  if (!length(payload$data)) {
    return(summarize_times("PurpleAir", if (payload$average == 60) "hour" else "day", integer(), numeric()))
  }
  timestamp_position <- match("time_stamp", unlist(payload$fields))
  stopifnot(!is.na(timestamp_position))
  stamps <- vapply(payload$data, function(row) as.character(row[[timestamp_position]]), character(1L))
  time <- if (all(grepl("^[0-9]+$", stamps))) as.numeric(stamps) else as.numeric(lubridate::ymd_hms(stamps, tz = "UTC"))
  summarize_times("PurpleAir", if (payload$average == 60) "hour" else "day",
                  rep(payload$sensor_index, length(time)), time)
})

summary <- do.call(rbind, c(clarity_summary, purpleair_summary))
summary$responses <- 1L
cat(R.version.string, "\n")
cat("Recorded April 2026 historical responses, counting repeats within each response:\n")
print(aggregate(cbind(responses, rows, repeat_rows, outside_april, off_hour_grid) ~ provider + frequency,
                data = summary, FUN = sum), row.names = FALSE)

combined <- do.call(rbind, clarity)
cat("\nClarity rows as combined across report files of the same frequency:\n")
for (segment in c("ordinary sensors", "reference sites")) {
  rows <- combined[combined$reference == (segment == "reference sites"), ]
  for (frequency in sort(unique(rows$frequency))) {
    current <- rows[rows$frequency == frequency, ]
    repeats <- sum(duplicated(current[c("datasource", "time")]))
    cat(segment, "|", frequency, "| rows:", nrow(current), "| repeated rows:", repeats, "\n")
  }
}
