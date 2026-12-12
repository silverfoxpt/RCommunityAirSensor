# F-10 The 75% completeness boundary in instant reports

The local monthly air sensor data check SOP puts incomplete data at or above 75% completeness in yellow when missing data is the only issue. Below 75% is red. This is stated for the recent hourly checks and archived completeness tables. The current controlling approval status of the SOP remains open. [SOP evidence and paragraph references](../DOCUMENTATION_EVIDENCE.md#L75).

The original report templates examined the percentage missing. Yellow included percentages up to and including 25%, and red included percentages at or above 25%. The templates applied red after yellow, leaving both recent and archived cells red at exactly 25% missing. [Clarity template](../../inst/report-templates/Report_ClarityTemplate.Rmd#L58) and [PurpleAir template](../../inst/report-templates/Report_PurpleAirTemplate.Rmd#L51).

## Offline reproduction

On 2026-12-11 (America/New_York), R 4.4.2 loaded the unmodified report functions and template color helpers from a temporary source copy at `3d694e4`. The sample uses a 30-day month with 720 expected hours and missing readings as the only issue. The script executed the recent summary and archive completeness functions, applied the actual template helpers to a `flextable`, and read the final cell backgrounds. The run exited 0 with existing locale warnings. [Example script](show_completeness_colors.R) and [run output](example-run.txt).

| Hours present | Hours missing | Completeness | Final background in both tables for both providers |
| --- | --- | --- | --- |
| 720 | 0 | 100% | Green |
| 541 | 179 | 75.14% | Yellow |
| 540 | 180 | 75% | Red |
| 539 | 181 | 74.86% | Red |

The example covers the table styles before PDF rendering. The report helpers round the missing percentage to two decimal places before the template applies a color. The selected examples straddle the threshold even at that precision.

```powershell
# Set $f10Scratch to a temporary source copy containing the two templates and
# the Report_Helper and Report_Generate files for both Clarity and PurpleAir.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F10/show_completeness_colors.R $f10Scratch
```

## Decision

The user approved following the SOP boundary. Exactly 75% completeness receives a yellow background when missing data is the only issue. Red on completeness grounds starts above 25% missing. [Resolution](RESOLUTION.md).
