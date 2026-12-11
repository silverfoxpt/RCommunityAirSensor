# F-06 Clarity humidity spike threshold

The [Clarity report](../../R/Report_GenerateClarity.R#L218) passes `relHumidInternal1HourMean.raw` to the [malfunction helper](../../R/Report_HelperClarity.R#L100). The helper searches for `humidity` in the column name. The Clarity field contains the abbreviation `relHumid`, so it uses the fallback of 100. This also bypasses caller-supplied values of `humidity_threshold`.

The [helper documentation](../../man/test_sensor_malfunction_result_report_clarity.Rd#L39) gives a default humidity threshold of 101. The [project draft evidence](../DOCUMENTATION_EVIDENCE.md#L72) specifies flagging readings strictly above 101% relative humidity. The draft's controlling status remains open.

## Executed example

The unmodified helper and the report's actual summary function ran on five synthetic hourly readings (100, 100.5, 101, 101.1 and 102% RH). The `humidity` column was a copy of the same values and served as a comparison.

| Input column | Humidity threshold argument | Readings flagged (% RH) | Report summary |
| --- | --- | --- | --- |
| `relHumidInternal1HourMean.raw` | Default | 100.5, 101, 101.1, 102 | `Outliers: 4` |
| `humidity` | Default | 101.1, 102 | `Outliers: 2` |
| `relHumidInternal1HourMean.raw` | 102 | 100.5, 101, 101.1, 102 | `Outliers: 4` |
| `humidity` | 102 | None | `No problem` |

Ran on 2026-12-11 (America/New_York) with R 4.4.2 and temporary copies of the two source files from the worktree at `1415381`. The command exited 0 with four locale startup warnings. The check covers the helper and extracted summary function. Full report rendering and live inputs were outside its scope. [Example script](show_humidity_spikes.R) and [recorded output](example-run.txt).

```powershell
$f06Scratch = Join-Path ([System.IO.Path]::GetTempPath()) ('RCommunityAirSensor-F06-' + [guid]::NewGuid())
New-Item -ItemType Directory -Path $f06Scratch -ErrorAction Stop | Out-Null
Copy-Item -LiteralPath @('R/Report_HelperClarity.R', 'R/Report_GenerateClarity.R') -Destination $f06Scratch -ErrorAction Stop
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F06/show_humidity_spikes.R $f06Scratch
```

## Proposed correction

Recognizing the Clarity field as humidity applies the existing strict cutoff of 101% by default and honors an explicit `humidity_threshold`. This excludes readings in the interval above 100% through 101% from the outlier count under the default. The user approved this correction on 2026-12-11. [Resolution](RESOLUTION.md).
