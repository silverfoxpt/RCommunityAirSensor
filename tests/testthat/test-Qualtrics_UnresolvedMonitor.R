# REQ-F02-001: empty categories preserve the accumulated unresolved list.
f02_monitor_rows <- function() {
  tibble::tibble(
    Label = c("PA-EXAMPLE", "CN-EXAMPLE"),
    DeviceID = c("PA1", "CN1"),
    SiteName = c("Site A", "Site B"),
    PATQuestion1 = "No", PAHQuestion1 = "No", PADQuestion1 = "No",
    CTQuestion1 = "No", CHQuestion1 = "No", CDQuestion1 = "No"
  )
}

f02_existing_issues <- function() {
  tibble::tibble(
    OriginDate = c("2026-02-01", "2026-03-01"),
    DeviceID = c("OLD1", "OLD2"),
    SiteName = c("Earlier site 1", "Earlier site 2"),
    Reason = c("TrackingFail", "HealthFail"),
    Resolved = c("No", "Yes")
  )
}

f02_consolidate <- function(monitors, existing) {
  consolidate <- concentrate_unresolved_monitor_qualtrics
  # Isolate only the upstream clock, not the consolidation logic.
  mockery::stub(consolidate, "Sys.Date", function() as.Date("2026-04-15"))
  consolidate(list(Monitors = monitors), existing)
}

test_that("TC-F02-001: clear categories preserve all incoming records", {
  existing <- f02_existing_issues()
  expect_identical(f02_consolidate(f02_monitor_rows(), existing), existing)
})

test_that("TC-F02-002: one tracking issue survives later empty categories", {
  monitors <- f02_monitor_rows()[1, ]
  monitors$PATQuestion1 <- "Needs follow-up (*)"

  expect_equal(
    f02_consolidate(monitors, f02_existing_issues()[0, ]),
    tibble::tibble(
      OriginDate = "2026-04-01", DeviceID = "PA1", SiteName = "Site A",
      Reason = "TrackingFail", Resolved = "No"
    )
  )
})

test_that("TC-F02-003: each category preserves prior records while appending", {
  # Hand-specified category/input/output correspondence, independent of the helper.
  cases <- tibble::tibble(
    question = c("PATQuestion1", "PAHQuestion1", "PADQuestion1",
                 "CTQuestion1", "CHQuestion1", "CDQuestion1"),
    sensor_row = c(1L, 1L, 1L, 2L, 2L, 2L),
    device = c("PA1", "PA1", "PA1", "CN1", "CN1", "CN1"),
    site = c("Site A", "Site A", "Site A", "Site B", "Site B", "Site B"),
    reason = c("TrackingFail", "HealthFail", "DataArchiveFail",
               "TrackingFail", "HealthFail", "DataArchiveFail")
  )
  existing <- f02_existing_issues()

  for (case_index in seq_len(nrow(cases))) {
    monitors <- f02_monitor_rows()
    monitors[[cases$question[case_index]]][cases$sensor_row[case_index]] <- "Issue (*)"
    new_issue <- tibble::tibble(
      OriginDate = "2026-04-01", DeviceID = cases$device[case_index],
      SiteName = cases$site[case_index], Reason = cases$reason[case_index],
      Resolved = "No"
    )
    # Base rbind joins two hand-specified expected blocks; no production oracle.
    expect_equal(
      f02_consolidate(monitors, existing), rbind(existing, new_issue),
      info = cases$question[case_index]
    )
  }
})

test_that("TC-F02-004: all six categories accumulate without dropping prior rows", {
  monitors <- f02_monitor_rows()
  monitors[1, c("PATQuestion1", "PAHQuestion1", "PADQuestion1")] <- "Issue (*)"
  monitors[2, c("CTQuestion1", "CHQuestion1", "CDQuestion1")] <- "Issue (*)"
  existing <- f02_existing_issues()
  new_issues <- tibble::tibble(
    OriginDate = rep("2026-04-01", 6),
    DeviceID = c("PA1", "PA1", "PA1", "CN1", "CN1", "CN1"),
    SiteName = c("Site A", "Site A", "Site A", "Site B", "Site B", "Site B"),
    Reason = c("TrackingFail", "HealthFail", "DataArchiveFail",
               "TrackingFail", "HealthFail", "DataArchiveFail"),
    Resolved = rep("No", 6)
  )

  expect_equal(f02_consolidate(monitors, existing), rbind(existing, new_issues))
})

test_that("TC-F02-005: no monitor observations preserve incoming schema and rows", {
  no_monitors <- f02_monitor_rows()[0, ]
  existing <- f02_existing_issues()
  expect_identical(f02_consolidate(no_monitors, existing), existing)
  expect_identical(f02_consolidate(no_monitors, existing[0, ]), existing[0, ])
})

test_that("MQ-U06: a literal asterisk adds a health issue and preserves prior records", {
  monitors <- f02_monitor_rows()[c(1L, 1L), ]
  monitors$DeviceID <- c("1234", "654321")
  monitors$SiteName <- c("East", "West")
  monitors$PAHQuestion1 <- c("Cable loose", "Cable loose (*)")
  existing <- f02_existing_issues()[1L, ]

  expect_identical(
    f02_consolidate(monitors, existing),
    rbind(existing, tibble::tibble(OriginDate = "2026-04-01", DeviceID = "654321",
                                  SiteName = "West", Reason = "HealthFail", Resolved = "No"))
  )
})
