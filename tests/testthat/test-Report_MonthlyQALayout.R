test_that("TEST-MQL-991: monthly QA tables fit the page with compact cells", {
  template <- system.file("report-templates", "Qualtrics_Monthly_SurveyReportTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  question_path <- system.file("extdata", "CSV", "Imports", "MonthlyUpdateQuestion.csv",
                               package = "CoAirSensor", mustWork = TRUE)
  fixture <- new.env(parent = environment())
  sys.source(testthat::test_path("fixtures", "monthly-qa-layout.R"), envir = fixture)
  data <- fixture$monthly_qa_layout_data(utils::read.csv(question_path))

  defaults <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, defaults))
  template_env <- new.env(parent = environment())
  template_env$`%>%` <- magrittr::`%>%`
  template_env$params <- list(myData = data)
  lines <- readLines(template, warn = FALSE)
  start <- which(startsWith(lines, "```{r"))[[1L]]
  code <- knitr::purl(text = lines[start:length(lines)], documentation = 0, quiet = TRUE, envir = template_env)
  results <- lapply(parse(text = code), function(expr) withVisible(eval(expr, template_env)))
  tables <- Filter(function(result) result$visible && inherits(result$value, "flextable"), results)
  tables <- lapply(tables, `[[`, "value")

  expect_length(tables, 16L)
  expect_true(all(vapply(tables, function(table) table$properties$layout == "fixed", logical(1))))
  page_widths <- vapply(tables, function(table) {
    widths <- dim(table)$widths
    sum(round(widths, 2)) + length(widths) * 2 * table$properties$opts_pdf$tabcolsep / 72.27
  }, numeric(1))
  expect_lte(max(page_widths), 8.5 - 3 / 2.54)
  for (part in c("header", "body")) {
    paragraph_styles <- lapply(tables, function(table) table[[part]]$styles$pars)
    cell_styles <- lapply(tables, function(table) table[[part]]$styles$cells)
    expect_lte(max(vapply(paragraph_styles, function(style) max(c(0, style$padding.left$data)), numeric(1))), 5)
    expect_lte(max(vapply(cell_styles, function(style) max(c(0, style$border.width.right$data)), numeric(1))), 0.5)
    expect_lte(max(vapply(cell_styles, function(style) max(c(0, style$border.width.bottom$data)), numeric(1))), 1)
  }

  health <- tables[[12L]]
  widths <- dim(health)$widths
  identifiers <- match(c("ID", "Code"), names(widths))
  expect_true(all(widths[identifiers] >= flextable::dim_pretty(health)$widths[identifiers]))
  expect_identical(health$body$dataset$ID, c("CNQA10001", "CNQA10002"))
  expect_identical(health$body$dataset$Code, c("WMWM", "JWP"))
  expect_identical(health$body$dataset[["Signal Strength"]], rep("At least one bar", 2L))
  expect_identical(unname(health$body$styles$cells$background.color$data[2L, "Overall Status"]), "#FBEC5D")
  unresolved <- tables[[16L]]
  expect_identical(unresolved$body$dataset$Notes, data$UnresolvedNotes$Notes)
  expect_identical(unname(unresolved$body$styles$cells$background.color$data[, "Resolved"]),
                   c("lightgreen", "#fb6768"))
})
