# Run with Rscript --vanilla and pass a temporary directory containing the source files.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1L]]))
report <- new.env(parent = globalenv())
report$`%>%` <- magrittr::`%>%`
report$months <- function(n) lubridate::period(month = n)
for (file in c("Helper_File.R", "Analysis_CalculateMain.R", "Download_HelperPurpleAir.R")) {
  sys.source(file.path(args[[1L]], file), envir = report)
}

ids <- c("1234", "12345", "123456", "1234567")
workbook <- openxlsx::createWorkbook()
openxlsx::addWorksheet(workbook, "MonitorStatus")
openxlsx::addWorksheet(workbook, "ReferenceSiteData")
monitors <- data.frame(
  Label = paste0("PA-", nchar(ids)), `API ID` = ids,
  `Dashboard/API Organization ID` = "EXAMPLE", `Location Short Code` = "LAB",
  `Deployed Site Location` = "Synthetic site", `Data Sharing Setting` = "public",
  check.names = FALSE
)
reference <- data.frame(`Datasource ID` = "R_TEST", `Site Name` = "Reference site",
                        `Short Code` = "REF", `Collect PM2.5` = TRUE, `Collect NO2` = TRUE,
                        check.names = FALSE)
openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
openxlsx::writeData(workbook, "ReferenceSiteData", reference, startRow = 2L)

root <- tempfile("f15-archive-")
archive <- file.path(root, "CSV", "PurpleAir", "PurpleAir.2026-04-01.2026-04-30")
dir.create(archive, recursive = TRUE)
openxlsx::saveWorkbook(workbook, file.path(root, "CAMNMonitorTracking.xlsx"))
Sys.setenv(UPLOAD_ROOT_FOLDER = root)
for (id in ids) {
  readings <- data.frame(time_stamp = "2026-04-01T00:00:00Z", sensor_index = id,
                         pm2.5_atm = 12, pm2.5_alt = 11)
  for (frequency in c("Daily", "Hourly")) {
    report$save_aq_to_csv(id, readings, "Synthetic", "LAB", frequency, archive, as.Date("2026-05-02"))
  }
}

month <- as.Date("2026-04-01")
tracked <- report$read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = root)
archived <- report$load_purple_air_data_from_archive(month)
analysis <- report$load_data_from_month_purpleAir(month, upload_root_folder = root, records_folder = root)
cat(R.version.string, "\n")
print(data.frame(Digits = nchar(ids), ID = ids, Workbook = ids %in% tracked$DeviceID,
                 Archive_daily = ids %in% names(archived$Daily), Archive_hourly = ids %in% names(archived$Hourly),
                 Analysis = ids %in% analysis$PurpleAirInfo$DeviceID), row.names = FALSE)
cat("Actual keys on the archived hourly data list:\n")
dput(names(archived$Hourly))

bundled <- report$read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = "inst/extdata")
cat("\nID lengths in the bundled example workbook's PurpleAir sensor list:\n")
print(table(digits = nchar(bundled$DeviceID)))
