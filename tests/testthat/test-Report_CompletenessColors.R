# REQ-F10-001: 540 of 720 hours is 75% complete and is yellow for missing data alone.
f10_table_backgrounds <- function(platform, recent, archived) {
  template <- system.file("report-templates", paste0("Report_", platform, "Template.Rmd"),
                          package = "CoAirSensor", mustWork = TRUE)
  testthat::skip_if_not(file.exists(template), "Source instant-report template unavailable")
  template_env <- new.env(parent = environment())
  template_env$`%>%` <- magrittr::`%>%`
  template_env$params <- list(debugTurnOn = TRUE)
  code <- knitr::purl(text = readLines(template, warn = FALSE), documentation = 0,
                     quiet = TRUE, envir = template_env)
  expressions <- parse(text = code)
  for (name in c("check_yellow_highlight_condition", "check_red_highlight_condition", "colorColumn")) {
    definition <- Filter(function(expr) {
      is.call(expr) && identical(expr[[1L]], quote(`<-`)) &&
        identical(expr[[2L]], as.name(name))
    }, expressions)
    if (length(definition) != 1L) stop("Expected one template definition for ", name)
    eval(definition[[1L]], template_env)
  }

  table <- flextable::flextable(data.frame(Recent = recent, Archived = archived))
  table <- template_env$colorColumn(table, "Recent")
  table <- template_env$colorColumn(table, "Archived", missing_prefix = "Miss:", no_problem_text = "Full")
  unname(table$body$styles$cells$background.color$data)
}

f10_expect_boundary_colors <- function(platform) {
  actual <- f10_table_backgrounds(
    platform,
    recent = c("No problem", "Timestamps missing: 24.86%", "Timestamps missing: 25.00%",
               "Timestamps missing: 25.14%"),
    archived = c("Full", "Miss: 24.86 %", "Miss: 25.00 %", "Miss: 25.14 %")
  )
  expected <- c("#80EF80", "#FFEE8C", "#FFEE8C", "#FAA0A0")
  expect_identical(actual, cbind(expected, expected, deparse.level = 0))
}

f10_expect_issue_colors <- function(platform) {
  actual <- f10_table_backgrounds(
    platform,
    recent = c("Timestamps missing: 25.00%\nTimestamps duplicates: 1",
               "Timestamps missing: 24.86%\nTimestamps duplicates: 1",
               "Outliers: 1\nTimestamps missing: 24.86%", "Timestamps missing: unknown"),
    archived = c("Null", "Miss: unavailable", "Unexpected", "No data")
  )
  expect_identical(actual, matrix("#FAA0A0", nrow = 4L, ncol = 2L))
}

test_that("TC-F10-001: Clarity colors the 75 percent boundary yellow", {
  f10_expect_boundary_colors("Clarity")
})

test_that("TC-F10-002: PurpleAir colors the 75 percent boundary yellow", {
  f10_expect_boundary_colors("PurpleAir")
})

test_that("TC-F10-003: Clarity colors mixed issues and malformed summaries red", {
  f10_expect_issue_colors("Clarity")
})

test_that("TC-F10-004: PurpleAir colors mixed issues and malformed summaries red", {
  f10_expect_issue_colors("PurpleAir")
})
