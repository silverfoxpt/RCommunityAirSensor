monthly_qa_layout_data <- function(questions) {
  monitors <- tibble::tibble(
    DeviceID = c("555901", "CNQA10001", "CNQA10002"),
    ShortCode = c("APPA", "WMWM", "JWP"),
    SiteName = c("Oak Station", "Riverside Community Center", "Pine Station"),
    Label = c("PA", "CN", "CN")
  )
  monitors[questions$QuestionTag] <- rep(list(rep("Normal", nrow(monitors))), nrow(questions))
  monitors$PATQuestion1 <- monitors$CTQuestion1 <- "Online"
  monitors$PATQuestion2 <- monitors$CTQuestion2 <- ""
  monitors$PAHQuestion1 <- "Connected"
  monitors$PAHQuestion2 <- "70% or higher"
  monitors$CHQuestion1 <- c("Healthy", "Healthy", "Unhealthy (*)")
  monitors$CHQuestion2 <- "At least one bar"
  monitors$CHQuestion3 <- "At least 30%"
  monitors$PAHQuestion6 <- ""
  monitors$CHQuestion8 <- c("", "", "Inspect the signal and verify the bracket before replacing the monitor.")
  monitors$PADQuestion1 <- monitors$CDQuestion1 <- "Exist. Correctly labeled."
  monitors$PADQuestion4 <- monitors$CDQuestion4 <- "Incomplete, consistent with tracking"
  monitors$PADQuestion5 <- monitors$CDQuestion5 <- ""

  list(
    PersonnelInfo = tibble::tibble(
      FirstName = c("April", "Morgan"), LastName = c("Chen", "Park"),
      Email = c("april@example.test", "morgan@example.test"), Submitted = c("Yes", "No"), Role = "Analyst"
    ),
    Monitors = monitors,
    QuestionOtherInfo = questions,
    UnresolvedNotes = tibble::tibble(
      OriginDate = as.Date(c("2026-11-01", "2026-11-01")), DeviceID = monitors$DeviceID[2:3],
      SiteName = monitors$SiteName[2:3], Reason = c("DataArchiveFail", "HealthFail"),
      Resolved = c("Yes", "No"), Notes = c("Archive labels corrected", "Bracket inspection scheduled")
    )
  )
}
