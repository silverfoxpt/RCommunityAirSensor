# Pass a temporary source directory with Helper_Time.R and Analysis_HelperFunction.R.
# An optional second argument points to the recorded test fixture directory.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) %in% 1:2, dir.exists(arguments[[1L]]))
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
sys.source(file.path(arguments[[1L]], "Helper_Time.R"), envir = report)
sys.source(file.path(arguments[[1L]], "Analysis_HelperFunction.R"), envir = report)

data <- list(
  SENSOR = data.frame(datasourceId = "SENSOR", raw = c(10, 12), calibrated = c(9, 11)),
  REF = data.frame(datasourceId = "REF", raw = c(20, 24), calibrated = c(19, 23))
)
info <- data.frame(DeviceID = c("SENSOR", "REF"), ShortCode = "SITE", Type = c("Sensor", "Reference"))
plot <- report$generate_double_box_plot(data, "raw", "calibrated", "PM2.5", "Example", info,
                                        "Raw", "Calibrated", type = "PM25")
print(with(plot$data, table(datasourceId, variable)))
cat("Boxplot groups built:", nrow(ggplot2::ggplot_build(plot)$data[[1L]]), "\n")

if (length(arguments) == 2L) {
  fixtures <- list.files(arguments[[2L]], pattern = "[.]csv$", full.names = TRUE, recursive = TRUE)
  for (path in fixtures) {
    rows <- read.csv(path)
    reference <- rows[grepl("^R", rows$sourceId), , drop = FALSE]
    raw_fields <- grep("^(pm2_5ConcMass|no2Conc).*HourMean[.]raw$", names(reference), value = TRUE)
    present <- vapply(reference[raw_fields], function(field) sum(!is.na(field)), integer(1L))
    cat(basename(path), "reference rows:", nrow(reference), "| nonmissing reference raw fields:", sum(present), "\n")
  }
}
