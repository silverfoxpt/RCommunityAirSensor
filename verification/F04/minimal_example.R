# Created before F-04A; reruns current records-folder routing with synthetic workbooks.
# Run from repository root: Rscript --vanilla verification/F04/minimal_example.R
run_example <- function() {
  implementation <- new.env(parent = globalenv())
  implementation$`%>%` <- magrittr::`%>%`
  for (file in c("R/setupFolderStructure.R", "R/Helper_Time.R",
                 "R/Helper_File.R", "R/Download_PurpleAir.R")) {
    for (definition in parse(file)) {
      if (is.call(definition) && identical(definition[[1]], as.name("<-")) &&
          is.call(definition[[3]]) &&
          identical(definition[[3]][[1]], as.name("function"))) {
        eval(definition, envir = implementation)
      }
    }
  }

  root <- withr::local_tempdir()
  folder_a <- file.path(root, "A")
  folder_b <- file.path(root, "B")
  output <- file.path(root, "output")
  dir.create(folder_a)
  dir.create(folder_b)
  implementation$setup_folder_and_file_structure(output)

  # Setup supplies canonical workbook schemas; sensor identities are hand-specified.
  for (entry in list(list(folder = folder_a, id = "555001"),
                     list(folder = folder_b, id = "555002"))) {
    path <- suppressMessages(implementation$setup_excel_file(entry$folder))
    workbook <- openxlsx::loadWorkbook(path)
    monitor <- data.frame(
      Label = "PA-EXAMPLE", Type = "PurpleAir", `Hardware ID` = "EXAMPLE",
      `API ID` = entry$id, `Dashboard/API Organization ID` = "EXAMPLE",
      `Location Short Code` = "SITE", `Deployed Site Location` = "Example site",
      `Data Sharing Setting` = "public", Owner = "Synthetic owner",
      check.names = FALSE
    )
    openxlsx::writeData(workbook, "MonitorStatus", monitor, startRow = 2)
    openxlsx::saveWorkbook(workbook, path, overwrite = TRUE)
  }

  withr::local_envvar(c(RECORDS_ROOT_FOLDER = folder_a))
  cat("Environment RECORDS_ROOT_FOLDER: A (sensor 555001)\n")
  cat("Explicit records_folder argument: B (sensor 555002)\n")
  cat("Workbook B validates:", implementation$check_excel_file(folder_b), "\n")

  download <- implementation$save_purpleAir_to_csv
  # Execute the real metadata reader, then stop BEFORE API/export setup.
  mockery::stub(download, "read_monitor_info_from_monitor_tracking", function(...) {
    selected <- implementation$read_monitor_info_from_monitor_tracking(...)
    cat("Actual sensor selected by downloader:", selected$DeviceID, "\n")
    stop("DEMONSTRATION_STOP", call. = FALSE)
  })
  tryCatch(
    download(
      as.Date("2026-05-02"), root_folder = output, records_folder = folder_b,
      purpleair_api_key = "synthetic-unused-key", is_testing = TRUE
    ),
    error = function(error) {
      if (!identical(conditionMessage(error), "DEMONSTRATION_STOP")) stop(error)
      cat("Stopped before any API request or sensor export.\n")
    }
  )
}
run_example()
