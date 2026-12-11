timestamps <- c("2026-01-15T04:30:00Z", "2026-07-15T04:30:00Z")
instants <- as.POSIXct(timestamps, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
clock_format <- "%Y-%m-%d %H:%M %z"
comparison <- data.frame(
  timestamp = timestamps,
  fixed_UTC_minus_05 = format(instants, clock_format, tz = "Etc/GMT+5"),
  local_Eastern = format(instants, clock_format, tz = "America/New_York")
)
print(comparison, row.names = FALSE)
