## R CMD check results

CoAirSensor 0.1.0 is a first submission.

| Check environment | Command | Result |
| --- | --- | --- |
| Windows, R-devel r91121 | `R CMD check --as-cran` | 0 errors, 0 warnings, 1 note |
| Windows, R 4.6.2 | `R CMD check --as-cran --no-manual` | 0 errors, 0 warnings, 0 notes |
| Windows, R 4.4.0 | `R CMD check --as-cran --no-manual` | 0 errors, 0 warnings, 1 note |

R-devel's note identifies a new submission. The R 4.4.0 note reports
27 non-default imports. Those imports support the download, data processing,
workbook, survey, and reporting workflows. The same count is informational on
R 4.6.2 and R-devel.

All three checks installed the preflight tarball, ran the examples and
offline tests, and rebuilt the nine vignettes. The R-devel check passed the
PDF and HTML manual checks. The two Qualtrics PDF tests ran on R 4.6.2 and
R-devel and were skipped under the CRAN test profile on R 4.4.0.

The subsequent documentation revision restored four report excerpts with
identifying details omitted, covered, or replaced by generic labels.
`R CMD build --no-manual` rebuilt all nine vignettes with the restored figures.
The bundled CSV examples and API test responses use synthetic measurements.
