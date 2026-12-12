# Use four- to six-digit PurpleAir sensor indexes

The monitor workbook and both PurpleAir archive readers now apply the same four- to six-digit rule. The archive readers preserve the full index in daily and hourly data keys. Instant reports use the complete index for file-presence checks. A file for `12345` therefore satisfies the check for `12345` only. [PurpleAir sensor index guide](https://community.purpleair.com/t/sensor-indexes-and-read-keys/4000) and [approved decision](DISCUSSION.md#sensor-id-lengths).

Revision 5 records the range in the PurpleAir data check section and names the `API ID` field on `MonitorStatus`. The revision header and summary were updated. Revision 4 retains its original hash. [SOP v5](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v5 Full Automation.docx>) and [SOP check](sop-v5-check.txt).

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `31e9f3c` | Passed with recorded warnings | [Baseline](id-range-baseline.log) |
| Regressions at `31e9f3c` | All three cases exposed the original behavior | [Before](id-range-before.log) |
| Regressions on the corrected source | Three cases and 15 assertions passed | [After](id-range-regression.log) |
| Synthetic workbook and archive example | Four-, five- and six-digit IDs passed both checks and reached the analysis metadata. The seven-digit ID was filtered out. | [Before](purpleair-id-example.txt) and [after](purpleair-id-after.txt) |
| Three isolated mutations | Tests detected the old workbook limit, the six-digit-only archive rule and prefix matching in the report | [Mutation results](id-range-mutations.log) |
| Full suite after restoration | Passed with recorded warnings | [Full suite](id-range-suite.log) |
| Generated help | All three updated topics passed `checkRd()` | [Generation](id-range-documentation.log) and [help check](id-range-check-rd.log) |
| SOP v5 | Opened with `officer`. Document comparison confirmed the header, revision summary and new instruction. | [Verification script](check_sop_revision.R) and [output](sop-v5-check.txt) |

```powershell
# Set $f15Source to an isolated package source directory containing the updated files.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f15Source '^PurpleAir_IDRange$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F15/run_id_mutations.R $f15Source
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F15/show_purpleair_ids.R (Join-Path $f15Source 'R')
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F15/check_sop_revision.R 'human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v4 Full Automation.docx' 'human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v5 Full Automation.docx'
```

The instant report regression uses the actual workbook and archive readers with synthetic provider responses and captures the table passed to the report template. [Regression cases](../../tests/testthat/test-PurpleAir_IDRange.R).

## Cite ALT-CF3 in the calibrated PM2.5 statistics

The first paragraph of the calibrated daily PM2.5 statistics section identifies PurpleAir's `pm2.5_alt` as ALT-CF3 with links to the API documentation and the original calibration paper. The report continues to display the PurpleAir estimate under Calibrated. [Report template](../../inst/report-templates/Analysis_TemplatePM2_5.Rmd#L39).

TC-F15-004 knitted the analysis templates with the synthetic inputs from the F-13 report check. Pandoc's HTML output placed the note and both hyperlinks immediately under the calibrated statistics heading. Pandoc's LaTeX output included both links. TinyTeX stopped before creating a PDF because it could not resolve the local AppData path. [Knit and link checks](alt-report-knit.log) and [PDF attempt](alt-report-render.log).
