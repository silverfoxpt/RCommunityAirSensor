download_replay_root <- function(root) {
  # Only the tracked workbook is needed from extdata.
  workbook <- system.file("extdata", "CAMNMonitorTracking.xlsx", package = "CoAirSensor", mustWork = TRUE)
  stopifnot(file.copy(workbook, root))
  suppressMessages(setup_folder_and_file_structure(root))
  root
}
