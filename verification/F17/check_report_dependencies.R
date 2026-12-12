# Run with Rscript --vanilla --default-packages=NULL.
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 3L, all(dir.exists(arguments)))
library(CoAirSensor, lib.loc = arguments[[1L]])
template_dir <- file.path(arguments[[2L]], "inst", "report-templates")
if (!dir.exists(template_dir)) template_dir <- file.path(arguments[[2L]], "data-raw")
Sys.setenv(RSTUDIO_PANDOC = arguments[[3L]])

for (provider in c("Clarity", "PurpleAir")) {
  path <- file.path(template_dir, paste0("Report_", provider, "Template.Rmd"))
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  fences <- which(grepl("^```", lines))
  helper_code <- lines[seq.int(fences[[1L]] + 1L, fences[[2L]] - 1L)]
  render_env <- new.env()
  eval(parse(text = helper_code, encoding = "UTF-8"), envir = render_env)
  rows <- data.frame(Recent = c("No problem", "Timestamps missing: 25.00%", "Timestamps missing: 26.00%"))
  table <- render_env$colorColumn(flextable::flextable(rows), "Recent")
  colors <- unname(table$body$styles$cells$background.color$data[, 1L])
  stopifnot(identical(colors, c("#80EF80", "#FFEE8C", "#FAA0A0")))
  cat(provider, "instant report applied all three expected colors.\n")
}

tags <- c("PATQuestion1", "PAHQuestion1", "PADQuestion1", "CTQuestion1", "CHQuestion1", "CDQuestion1",
          "PATQuestion2", "PAHQuestion6", "PADQuestion5", "CTQuestion2", "CHQuestion8", "CDQuestion5")
question_info <- data.frame(QuestionTag = tags, QuestionColumnName = paste(tags, "Notes"))
monitors <- data.frame(DeviceID = c("PA-f17-123456", "CN-f17-ABC"), ShortCode = "TEST",
                       Label = c("PA", "CN"), SiteName = "Synthetic site")
for (tag in tags) monitors[[tag]] <- "Synthetic response"
monitors$PATQuestion2 <- "Tracking-detail-marker"
personnel <- data.frame(FirstName = "Test", LastName = "Person", Email = "person@example.test",
                        Submitted = "Yes", Role = "Operator")
unresolved <- data.frame(OriginDate = as.Date("2026-04-01"), DeviceID = "CN-f17-ABC", SiteName = "Synthetic site",
                         ShortCode = "TEST", Resolved = "No", Notes = "Synthetic-follow-up")
report_data <- list(Monitors = monitors, QuestionOtherInfo = question_info,
                    PersonnelInfo = personnel, UnresolvedNotes = unresolved)

output_dir <- tempfile("f17-monthly-report-")
dir.create(output_dir)
template <- file.path(output_dir, "Qualtrics_Monthly_SurveyReportTemplate.Rmd")
stopifnot(file.copy(file.path(template_dir, basename(template)), template))
report <- rmarkdown::render(template, envir = new.env(), run_pandoc = FALSE, quiet = TRUE,
                            params = list(title = "Synthetic monthly report", myData = report_data))
report_text <- paste(readLines(file.path(output_dir, basename(report)), warn = FALSE), collapse = "\n")
stopifnot(grepl("Tracking-detail-marker", report_text, fixed = TRUE),
          grepl("Synthetic-follow-up", report_text, fixed = TRUE),
          !any(c("package:stats", "package:utils", "package:dplyr") %in% search()))
cat("Monthly Qualtrics report knitted with the selected columns and without those packages attached.\n")
