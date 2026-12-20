#' Validate, convert, and format report timestamps
#'
#' Reports use IANA timezones. The aliases `"UTC-5"`, `"UTC-05"`, and
#' `"UTC-05:00"` select fixed UTC-05:00 (`"Etc/GMT+5"`) year-round.
#' Use `"America/New_York"` for Eastern time with daylight saving.
#'
#' @param timezone One timezone name. Pass the value from
#'   `normalize_report_timezone()` to `report_time()` or
#'   `report_timezone_label()`.
#' @param timestamp A vector of POSIX timestamps, dates, Unix epoch seconds,
#'   or timestamp strings with or without a numeric offset. Strings without
#'   an offset are interpreted in UTC.
#' @return `normalize_report_timezone()` returns a validated timezone name
#'   and errors for unsupported input. `report_timezone_label()` returns its
#'   display label. `report_time()` returns a POSIXct vector in the requested
#'   timezone. `format_report_time()` returns ISO 8601 strings with their offset
#'   or a trailing `Z` for UTC.
#' @keywords internal
normalize_report_timezone <- function(timezone) {
  if (is.character(timezone) && length(timezone) == 1L && !is.na(timezone)) {
    if (timezone %in% c("UTC-5", "UTC-05", "UTC-05:00")) return("Etc/GMT+5")
    if (timezone %in% c("UTC", OlsonNames())) return(timezone)
  }
  stop('timezone must be an IANA name such as "America/New_York", "UTC", or "UTC-5".', call. = FALSE)
}

#' @rdname normalize_report_timezone
report_timezone_label <- function(timezone) {
  if (timezone == "Etc/GMT+5") "UTC-05:00" else timezone
}

#' @rdname normalize_report_timezone
report_time <- function(timestamp, timezone) {
  # Provider timestamps without an explicit offset and epochs are in UTC.
  instant <- if (is.character(timestamp) || is.factor(timestamp)) {
    lubridate::parse_date_time(as.character(timestamp), c("ymd HMSz", "ymd HMS", "ymd"),
      tz = "UTC", quiet = TRUE
    )
  } else {
    as.POSIXct(timestamp, origin = "1970-01-01", tz = "UTC")
  }
  lubridate::with_tz(instant, tzone = timezone)
}

# Keep clock mocks inside the package during tests.
.workflow_today <- function() Sys.Date()
.workflow_now <- function() Sys.time()

#' Convert and check workflow dates
#'
#' `report_date_in_timezone()` takes the calendar date of a POSIX timestamp
#' in the requested timezone and converts other date inputs with
#' [lubridate::as_date()]. `checked_workflow_date()` also rejects invalid
#' and future dates.
#'
#' @param date Date, date string, or POSIX timestamp. Supply one value to
#'   `checked_workflow_date()`.
#' @param timezone IANA timezone used to interpret POSIX timestamps and
#'   determine today's date. When `NULL` in `checked_workflow_date()`, use
#'   [lubridate::as_date()] and compare to [Sys.Date()].
#' @param argument Name of the date parameter to show in validation errors.
#' @return A Date vector. `checked_workflow_date()` returns one Date.
#' @keywords internal
report_date_in_timezone <- function(date, timezone) {
  if (inherits(date, "POSIXt")) as.Date(date, tz = timezone) else lubridate::as_date(date)
}

#' @rdname report_date_in_timezone
checked_workflow_date <- function(date, argument = "current_date", timezone = NULL) {
  if (length(date) != 1L || !(is.character(date) || inherits(date, c("Date", "POSIXt")))) {
    stop(argument, " must specify one valid date.", call. = FALSE)
  }
  date_value <- if (is.null(timezone)) {
    suppressWarnings(lubridate::as_date(date))
  } else {
    suppressWarnings(report_date_in_timezone(date, timezone))
  }
  if (!is.finite(date_value)) {
    stop(argument, " must specify one valid date.", call. = FALSE)
  }
  today <- if (is.null(timezone)) .workflow_today() else as.Date(.workflow_now(), tz = timezone)
  if (date_value > today) {
    stop(argument, " cannot select a future date: ", date_value, call. = FALSE)
  }
  date_value
}

#' @rdname normalize_report_timezone
format_report_time <- function(timestamp, timezone) {
  timezone <- normalize_report_timezone(timezone)
  format_timestamp(report_time(timestamp, "UTC"), tz = timezone)
}

#' Supply the timezone to a report template
#'
#' Adds the timezone parameter if the template declares it in its YAML
#' front matter. This also supports older templates with fewer parameters.
#'
#' @param path Path to the R Markdown template.
#' @param params Named list of parameters to pass to the template.
#' @param timezone Timezone value for the report.
#' @return The parameter list, including `timezone` when the template declares it.
#' @keywords internal
report_template_params <- function(path, params, timezone) {
  # Older custom templates can still render with their original parameter list.
  if ("timezone" %in% names(rmarkdown::yaml_front_matter(path)$params)) {
    params$timezone <- timezone
  }
  params
}

#' Find the previous calendar month's boundaries
#'
#' The function locates the calendar month before the reference date in
#' the supplied timezone and returns its boundaries.
#'
#' @param time One Date, POSIXct timestamp, or date string used as the reference.
#' @param tz One timezone name, such as `"UTC"` (the default) or
#'   `"America/New_York"`. This determines the reference calendar month
#'   when `time` is a timestamp.
#' @param iso8601 Logical. Return ISO 8601 timestamp strings when `TRUE`
#'   (the default). Applies when `date_only = FALSE`.
#' @param date_only Logical. Return date strings when `TRUE`. Defaults to `FALSE`.
#' @param nextMonth Logical. If `TRUE`, return the first day or instant of the
#'   reference month as the exclusive end. The default is the last day or
#'   second of the preceding month.
#'
#' @return A list with `start` and `end` elements. With `date_only = TRUE`,
#'   each is a `YYYY-MM-DD` string. Otherwise they are ISO 8601 timestamp
#'   strings when `iso8601 = TRUE`, or POSIXct values when `FALSE`.
#'
#' @details
#' The download functions use UTC to select archive months. A report can
#' use a local timezone for the history window and displayed timestamps.
#' If the first midnight is skipped, the month begins at the first valid
#' instant. If it occurs twice, the month begins at the earlier instant.
#'
#' @examples
#' previous_month_bounds(as.Date("2026-06-01"), date_only = TRUE)
#' previous_month_bounds(as.Date("2026-06-01"), nextMonth = TRUE)
#' @seealso [save_clarity_to_csv()], [save_purpleAir_to_csv()]
#'
#' @export
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
previous_month_bounds <- function(time, tz = "UTC", iso8601 = TRUE, date_only = FALSE, nextMonth = FALSE) {
  # Calendar inputs already name a local date. Only instants need a timezone
  # conversion to determine the reference month.
  calendar_tz <- if (inherits(time, "Date") || is.character(time)) "UTC" else tz
  time <- as.POSIXct(time, tz = calendar_tz)
  current_month <- as.Date(format(time, "%Y-%m-01", tz = calendar_tz), format = "%Y-%m-%d")
  previous_month <- lubridate::floor_date(current_month - 1L, "month")

  # Resolve missing or repeated midnights explicitly across platforms.
  roll_dst <- c("boundary", "pre")
  current_month_start <- lubridate::force_tz(current_month, tzone = tz, roll_dst = roll_dst)
  previous_month_start <- lubridate::force_tz(previous_month, tzone = tz, roll_dst = roll_dst)
  chosen_end <- if (nextMonth) current_month_start else current_month_start - 1

  # If only the day is required, return in "YYYY-MM-DD" format
  if (date_only) {
    start_str <- format(previous_month_start, "%Y-%m-%d", tz = tz)
    end_str <- format(chosen_end, "%Y-%m-%d", tz = tz)
    return(list(start = start_str, end = end_str))
  }

  # Otherwise, follow the existing ISO 8601 formatting logic
  if (iso8601) {
    if (tz == "UTC") {
      # Format using 'Z' for UTC timezone
      start_str <- format(previous_month_start, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      end_str <- format(chosen_end, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    } else {
      # Format dates as ISO 8601 with numeric timezone offset
      start_str <- format(previous_month_start, "%Y-%m-%dT%H:%M:%S%z", tz = tz)
      end_str <- format(chosen_end, "%Y-%m-%dT%H:%M:%S%z", tz = tz)
    }
    return(list(start = start_str, end = end_str))
  } else {
    return(list(start = previous_month_start, end = chosen_end))
  }
}

# Example for package development
# formatted <- format_timestamp("2025-01-15T12:00:00Z")
# formatted_est <- format_timestamp("2025-01-15T12:00:00Z", tz = "America/New_York")

#' Format Timestamp to ISO 8601 Standard
#'
#' Converts timestamps to standardized ISO 8601 format with proper timezone handling.
#' Handles both UTC (with 'Z' suffix) and other timezones (with offset).
#'
#' @param timestamp Timestamp vector accepted by [convert_to_time()].
#' @param tz Character string specifying target timezone (default: "UTC")
#' @param original_format Format for character input. Defaults to ISO timestamps
#'   ending in `Z`. For a numeric offset in the input, use a matching format
#'   with `%z`.
#'
#' @return Character string in ISO 8601 format
#'
#' @details
#' Input strings without a numeric offset are interpreted in UTC.
#' The target timezone is applied to the output while preserving the instant.
#' UTC timestamps use 'Z' suffix, other timezones use numeric offset (e.g., "-05:00").
#' Automatically inserts colon in timezone offset for proper ISO 8601 compliance.
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
format_timestamp <- function(timestamp, tz = "UTC", original_format = "%Y-%m-%dT%H:%M:%SZ") {
  timestamp <- convert_to_time(timestamp, original_format = original_format)

  if (tz == "UTC") {
    # Format in ISO 8601 with 'Z' for UTC
    formatted <- format(timestamp, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  } else {
    # Format in ISO 8601 with numeric timezone offset
    formatted <- format(timestamp, "%Y-%m-%dT%H:%M:%S%z", tz = tz)
    # Insert a colon into the timezone offset (e.g., "-0500" becomes "-05:00")
    formatted <- sub("([+-]\\d{2})(\\d{2})$", "\\1:\\2", formatted)
  }

  return(formatted)
}

# Example for package development
# time_obj <- convert_to_time("2025-01-15T12:00:00Z")
# time_est <- convert_to_time("2025-01-15T12:00:00Z", tz = "America/New_York")

#' Convert Timestamp String to POSIXct Object
#'
#' Parses timestamp strings as UTC instants and returns them in the requested
#' output timezone. Input strings without a numeric offset are interpreted in UTC.
#'
#' @param timestamp Timestamp strings, POSIX timestamps, dates, or numeric
#'   seconds since the Unix epoch.
#' @param tz Character string specifying output timezone (default: "UTC")
#' @param original_format Format for character input. Defaults to ISO timestamps
#'   ending in `Z`. For a numeric offset in the input, use a matching format
#'   with `%z`.
#'
#' @return POSIXct object in specified timezone
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
convert_to_time <- function(timestamp, tz = "UTC", original_format = "%Y-%m-%dT%H:%M:%SZ") {
  instant <- as.POSIXct(timestamp, format = original_format, tz = "UTC")
  as.POSIXct(instant, tz = tz)
}

# Example for package development
# hours <- get_last_month_hours("2025-02-15")  # Returns hours in January 2025
# hours <- get_last_month_hours(Sys.Date())    # Hours in previous month

#' Calculate Total Hours in Previous Month
#'
#' Counts hourly UTC timestamps within the previous calendar month in the
#' selected timezone. Useful for validating hourly sensor data.
#'
#' @param date_str Character string or Date object representing the reference date
#' @param tz Timezone used for the calendar month. Defaults to UTC.
#'
#' @return Numeric value representing total hours in previous month
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
get_last_month_hours <- function(date_str, tz = "UTC") {
  bounds <- previous_month_bounds(date_str, tz = tz, iso8601 = FALSE, nextMonth = TRUE)
  first_hour <- lubridate::ceiling_date(report_time(bounds$start, "UTC"), "hour")
  end_hour <- lubridate::ceiling_date(report_time(bounds$end, "UTC"), "hour")
  as.numeric(difftime(end_hour, first_hour, units = "hours"))
}

# Update: 23/10/2025
# - Added comprehensive roxygen2 documentation
# - Added lubridate:: namespace prefixes
# - Added concept tags for consistency
