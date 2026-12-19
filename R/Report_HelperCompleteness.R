#' Check hourly archive coverage for one measurement
#'
#' Counts distinct whole UTC hours with a nonmissing measurement. With a
#' start time, coverage is restricted to the expected hourly interval.
#'
#' @param readings Data frame with archive timestamps and measurements.
#' @param field Name of the measurement column to check.
#' @param timestamp_field Name of the timestamp column. Values are parsed
#'   with [report_time()].
#' @param expected_count Positive integer number of expected hours.
#' @param start_time First expected whole UTC hour, included in the interval.
#'   Supply `NULL` to count valid hours anywhere in the supplied data.
#' @return One string, either `"Null"` for an absent column, `"Full"` for
#'   complete coverage, or missing coverage in the form `"Miss: 25.00 %"`.
#' @keywords internal
check_archive_field_completeness <- function(readings, field, timestamp_field, expected_count, start_time) {
  values <- readings[[field]]
  timestamps <- readings[[timestamp_field]]
  if (is.null(values) || is.null(timestamps)) return("Null")

  if (
    !is.numeric(expected_count) || length(expected_count) != 1L ||
      !is.finite(expected_count) || expected_count < 1 || expected_count %% 1 != 0
  ) {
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

#' Find prolonged runs of repeated hourly values
#'
#' Splits runs when the value changes or the gap between readings exceeds
#' one hour. Missing measurements are represented by `-9999`.
#'
#' @param values Numeric measurements in chronological order.
#' @param timestamps Corresponding POSIX timestamps or epoch seconds, ordered
#'   from earliest to latest.
#' @param threshold_hours Minimum elapsed run duration in hours. Runs must
#'   strictly exceed this value.
#' @return A tibble with the value, length, start and end indices, start and
#'   end timestamps, and elapsed hours for each qualifying run.
#' @keywords internal
find_prolonged_hourly_runs <- function(values, timestamps, threshold_hours) {
  values <- tidyr::replace_na(as.numeric(values), -9999)
  seconds <- as.numeric(timestamps)
  starts_run <- (values != dplyr::lag(values)) | (seconds - dplyr::lag(seconds) > 3600)
  run_lengths <- rle(cumsum(dplyr::coalesce(starts_run, TRUE)))$lengths
  ends <- cumsum(run_lengths)
  starts <- ends - run_lengths + 1

  tibble::tibble(
    value = values[starts],
    length = run_lengths,
    start_index = starts,
    end_index = ends,
    start_time = timestamps[starts],
    end_time = timestamps[ends],
    duration_hours = (seconds[ends] - seconds[starts]) / 3600
  ) %>%
    dplyr::filter(value == 0 | value == -9999 | length > 1L, duration_hours > threshold_hours)
}
