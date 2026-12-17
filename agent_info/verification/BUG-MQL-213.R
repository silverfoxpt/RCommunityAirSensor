# Run with Rscript --vanilla BUG-MQL-213.R <source-directory-or-installed> <output.pdf>.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
report_path <- c("report-templates", "Qualtrics_Monthly_SurveyReportTemplate.Rmd")
question_path <- c("extdata", "CSV", "Imports", "MonthlyUpdateQuestion.csv")
if (args[[1L]] == "installed") {
  template <- do.call(system.file, c(as.list(report_path), package = "CoAirSensor", mustWork = TRUE))
  questions <- do.call(system.file, c(as.list(question_path), package = "CoAirSensor", mustWork = TRUE))
} else {
  from_source <- function(path) do.call(file.path, as.list(c(args[[1L]], "inst", path)))
  template <- from_source(report_path)
  questions <- from_source(question_path)
}
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
fixture <- new.env()
sys.source(file.path(dirname(script), "..", "..", "tests", "testthat", "fixtures", "monthly-qa-layout.R"),
           envir = fixture)
data <- fixture$monthly_qa_layout_data(utils::read.csv(questions))

render_env <- new.env()
render_env$`%>%` <- magrittr::`%>%`
scratch <- tempfile("monthly-qa-layout-")
dir.create(scratch)
input <- file.path(scratch, basename(template))
stopifnot(file.copy(template, input))
pdf <- rmarkdown::render(input, envir = render_env, output_file = as.character(fs::path_abs(args[[2L]])),
                        params = list(title = "Qualtrics Monthly Air Sensor Data Check Report",
                                      subtitle = "Month of 12 - 2026", myData = data), quiet = TRUE)

pages <- pdftools::pdf_data(pdf)
right_edges <- vapply(pages, function(page) max(page$x + page$width), numeric(1))
right_margin <- 612 - 72 * 1.5 / 2.54
cat("PDF pages:", length(pages), "Text right edge (points):", max(right_edges), "\n")

health_page <- which(vapply(pages, function(page) {
  all(c("Internal", "Humidity", "CNQA10001", "WMWM") %in% page$text)
}, logical(1)))[[1L]]
page <- pages[[health_page]]
health_heading <- subset(page, text == "Internal")
device <- head(subset(page, text == "CNQA10001" & y > health_heading$y), 1L)
code <- subset(page, text == "WMWM" & y == device$y)
status <- subset(page, text == "Healthy" & y == device$y)
stopifnot(nrow(health_heading) == 1L, nrow(device) == 1L, nrow(code) == 1L, nrow(status) == 1L)
bitmap <- pdftools::pdf_render_page(pdf, page = health_page, dpi = 144, numeric = TRUE)
scanline <- bitmap[(device$y - 2L) * 2L, , 1:3]
rule_pixels <- which(scanline[, 1L] < 0.9 & scanline[, 1L] == scanline[, 2L] & scanline[, 2L] == scanline[, 3L])
rule_x <- (rule_pixels - 1L) / 2
divider <- function(left, right) min(rule_x[rule_x > left & rule_x < right], Inf)
id_gap <- divider(device$x, code$x) - (device$x + device$width)
code_gap <- divider(code$x, status$x) - (code$x + code$width)
cat("Clarity health clearance before next divider (points), ID:", id_gap, "Code:", code_gap, "\n")
cat("Clarity health ID text inset from page margin (points):", device$x - (612 - right_margin), "\n")
stopifnot(
  max(right_edges) <= ceiling(right_margin),
  is.finite(id_gap), id_gap > 0,
  is.finite(code_gap), code_gap > 0,
  device$x - (612 - right_margin) <= 10,
  "scheduled" %in% unlist(lapply(pages, `[[`, "text"))
)
