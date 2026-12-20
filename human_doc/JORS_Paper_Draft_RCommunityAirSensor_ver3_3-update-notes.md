# Updates for the CoAirSensor manuscript draft

## Page 6, archival completeness

Revise the paragraph and equation beginning “Archival completeness.”
The package evaluates each sensor and field on the hourly UTC grid for
the full calendar month. Let `N` be the number of expected hours and
`C_v` be the number of distinct expected whole UTC hours at which field
`v` has at least one nonmissing value. Report
`100 * (N - C_v) / N` as the percent missing. Zero contributes to coverage.
Multiple observations at the same expected hour count once. Invalid,
off-grid, and out-of-month timestamps contribute zero covered hours.
The same denominator applies to devices deployed or removed partway
through the month. This updates the draft's row-count and missing-value
formula to match the package implementation.
[Approved requirement REQ-INR-014](../agent_info/requirements/README.md#req-inr-014) ·
[Coverage implementation](../R/Report_HelperCompleteness.R) ·
[Vignette](../vignettes/data-quality-and-traceability.Rmd)

## Page 5, monthly Qualtrics workflow

Use the package filename `UnresolvedMonitor.csv` in the paragraph before
“Monthly automated Instant Reports.” Setup creates it under
`CSV/Imports/` in the upload root.
[Project setup code](../R/setupFolderStructure.R)
