# F-11 Anomaly rules in the SOP and paper draft

| Rule | SOP | Paper draft and current implementation |
| --- | --- | --- |
| Trend dominance | More than 95% of total data (paragraphs 43 and 91). | Draft page 6 gives at least 95%. Both report helpers include exactly 95%. The denominator is total readings. The first reading and comparisons involving missing values make no contribution to the rising or falling count. |
| Prolonged constant, zero or missing values | Longer than a few hours (paragraphs 41 and 89). The instructions repeat the checks for humidity (paragraphs 47 and 95). | Draft pages 5–6 and both helpers use a span strictly longer than 12 hours and exclude humidity from this particular check. |
| PM2.5 spike units | Reads `100 g/m³` (paragraphs 40 and 88). | Draft page 5 uses strictly above 100 µg/m³. Both helpers flag readings strictly above numeric 100. |

Re-extracted the SOP from its DOCX and the paper draft pages 5–6 using UTF-8 PDF extraction. The new extraction recovered the draft's explicit `≥ 0.95` and µg/m³ glyphs. The draft and implementation agree on the trend boundary and denominator. The SOP's wording supports the total-reading denominator and differs on equality. [SOP](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v3 Full Automation .docx>), [paper draft](../../human_doc/JORS_Paper_Draft_RCommunityAirSensor_ver3_3.pdf), [Clarity helper](../../R/Report_HelperClarity.R#L176) and [PurpleAir helper](../../R/Report_HelperPurpleAir.R#L176).

## Offline reproduction

On 2026-12-11 (America/New_York), R 4.4.2 executed both original helpers from a temporary source copy at `cedc149` with synthetic hourly measurements. The run exited 0 with the existing startup locale warnings. [Script](show_anomaly_rules.R) and [run output](example-run.txt).

| Case | Expected calculation for comparison | Observed in both helpers |
| --- | --- | --- |
| 20 steadily rising readings | 19 upward changes out of 20 total readings is 95%. Using the 19 adjacent comparisons as denominator would yield 100%. | Trend flagged under the inclusive threshold. |
| 21 steadily rising readings | 20 out of 21 total is greater than 95%. | Trend flagged. |
| 19 rising readings followed by one NA | 18 upward changes out of 20 total is 90%. | Trend clear. |
| Flat readings over 12 or 13 elapsed hours | At hourly cadence, 13 readings span 12 hours and 14 readings span 13 hours. | PM2.5 flagged at 13 hours only. Humidity unflagged in both cases. |
| PM2.5 values 99, 100 and 100.1 | A strict numeric cutoff above 100 selects only 100.1. | Only 100.1 was flagged. |

```powershell
$f11Scratch = Join-Path ([System.IO.Path]::GetTempPath()) ('RCommunityAirSensor-F11-' + [guid]::NewGuid())
New-Item -ItemType Directory -Path $f11Scratch -ErrorAction Stop | Out-Null
Copy-Item -LiteralPath @('R/Report_HelperClarity.R','R/Report_HelperPurpleAir.R') -Destination $f11Scratch -ErrorAction Stop
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F11/show_anomaly_rules.R $f11Scratch
```

## Decision

The user chose at least 95% in the SOP, the 12-hour flat-run threshold, and µg/m³ for the PM2.5 spike cutoff. Revision 4 records the implemented strict duration rule of more than 12 elapsed hours and lists the measurements it covers. [Resolution](RESOLUTION.md).
