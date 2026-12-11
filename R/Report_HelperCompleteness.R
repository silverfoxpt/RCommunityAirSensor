check_archive_field_completeness <- function(readings, field, timestamp_field, expected_count, start_time) {
  values <- readings[[field]]
  timestamps <- readings[[timestamp_field]]
  if (is.null(values) || is.null(timestamps)) return("Null")

  if (!is.numeric(expected_count) || length(expected_count) != 1L ||
      !is.finite(expected_count) || expected_count < 1 || expected_count %% 1 != 0) {
    stop("countThisMonth must be a positive whole number.", call. = FALSE)
  }

  stamps <- timestamps[!is.na(values) & !is.na(timestamps)]
  instants <- if (length(stamps)) as.numeric(report_time(stamps, "UTC")) else numeric()
  covered_hours <- unique(instants[is.finite(instants) & instants %% 3600 == 0])

  if (!is.null(start_time)) {
    first_hour <- as.numeric(report_time(start_time, "UTC"))
    if (length(first_hour) != 1L || !is.finite(first_hour) || first_hour %% 3600 != 0) {
      stop("start_time must identify the first expected UTC hour.", call. = FALSE)
    }
    end_time <- first_hour + expected_count * 3600
    covered_hours <- covered_hours[covered_hours >= first_hour & covered_hours < end_time]
  }

  missing_hours <- max(0L, expected_count - length(covered_hours))
  if (missing_hours == 0L) return("Full")

  missing_pct <- formatC(100 * missing_hours / expected_count, digits = 2, format = "f")
  paste0("Miss: ", missing_pct, " %")
}
