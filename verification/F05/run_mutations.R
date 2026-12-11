arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
source_copy <- normalizePath(arguments[[1]], winslash = "/")
runner <- normalizePath("verification/F01/run_tests.R", winslash = "/")
rscript <- file.path(R.home("bin"), "Rscript.exe")
mutations <- list(
  list(id = "M-F05-001", file = "R/Report_HelperClarity.R",
       old = "temperature_threshold = 60,", new = "temperature_threshold = 140,",
       expected = "TC-F05-001"),
  list(id = "M-F05-002", file = "R/Report_HelperClarity.R",
       old = "dplyr::filter(value > spike_threshold)",
       new = "dplyr::filter(value >= spike_threshold)",
       expected = c("TC-F05-001", "TC-F05-002", "TC-F05-003")),
  list(id = "M-F05-003", file = "data-raw/Report_ClarityTemplate.Rmd",
       old = 'expression("Temperature ("*degree*"C)")',
       new = 'expression("Temperature ("*degree*"F)")', expected = "TC-F05-004"),
  list(id = "M-F05-004", file = "data-raw/Report_ClarityTemplate.Rmd",
       old = "YLimits = c(NA_real_, NA_real_)", new = "YLimits = c(0, 135)",
       expected = "TC-F05-004")
)

run_mutation <- function(mutation) {
  path <- file.path(source_copy, mutation$file)
  original <- readBin(path, "raw", n = file.info(path)$size)
  original_text <- rawToChar(original)
  anchors <- gregexpr(mutation$old, original_text, fixed = TRUE)[[1]]
  stopifnot(length(anchors) == 1L, anchors[[1]] > 0)
  log <- file.path("verification/F05", paste0(mutation$id, ".log"))
  tryCatch({
    writeBin(charToRaw(sub(mutation$old, mutation$new, original_text, fixed = TRUE)), path)
    status <- system2(rscript,
      c("--vanilla", shQuote(runner), shQuote(source_copy), shQuote("^Clarity_Temperature$")),
      stdout = log, stderr = log)
    cat("\nRscript exit code:", status, "\n", file = log, append = TRUE)
    output <- paste(readLines(log, warn = FALSE), collapse = "\n")
    actual <- sort(unique(regmatches(output, gregexpr("TC-F05-[0-9]{3}", output))[[1]]))
    detected <- status != 0L && grepl("Failure (", output, fixed = TRUE) &&
      all(mutation$expected %in% actual)
    data.frame(Mutation_ID = mutation$id, File = mutation$file,
      Original = mutation$old, Mutated = mutation$new,
      Expected_Tests = paste(mutation$expected, collapse = ";"),
      Actual_Tests = paste(actual, collapse = ";"), Exit_Code = status,
      Detected = detected, Log = log)
  }, finally = writeBin(original, path))
}

results <- do.call(rbind, lapply(mutations, run_mutation))
write.csv(results, "verification/F05/MUTATIONS.csv", row.names = FALSE)
print(results[c("Mutation_ID", "Expected_Tests", "Actual_Tests", "Exit_Code", "Detected")])
stopifnot(all(results$Detected))
