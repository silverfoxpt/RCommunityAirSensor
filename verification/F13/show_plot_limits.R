# Run with Rscript --vanilla and pass a temporary copy of R/Analysis_HelperFunction.R beside Helper_Time.R.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, file.exists(arguments[[1L]]))
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
sys.source(file.path(dirname(arguments[[1L]]), "Helper_Time.R"), envir = report)
sys.source(arguments[[1L]], envir = report)

observations <- data.frame(
  startOfPeriod = paste0(seq.Date(as.Date("2026-04-02"), by = "day", length.out = 4), "T07:00:00Z"),
  value = c(10, 20, 30, 90)
)
plot <- report$generate_diurnal_boxplot_data(observations, "value", "PM2.5", "Hourly example")
built <- ggplot2::ggplot_build(plot)
layers <- built$data
cat("Readings in one hour-of-day group:", paste(observations$value, collapse = ", "), "\n")
cat("Median calculated by the boxplot:", layers[[5L]]$middle, "\n")
cat("Mean calculated by the blue line:", layers[[6L]]$y, "\n")
cat("Median of all four readings:", stats::median(observations$value), "\n")
cat("Mean of all four readings:", mean(observations$value), "\n")
cat("Displayed y range:", paste(built$layout$panel_params[[1L]]$y.range, collapse = " to "), "\n")
cat(attr(plot, "analysis_cutoff_details"))
