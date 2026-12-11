# F-07 Clarity historical report downloads

Clarity's request guide instructs clients to retrieve every file URL from a successful historical report. The polling guide says the response currently contains one URL and describes multiple files as a possibility for very long reports. The application's organization and single-device helpers both read `urls[[1]]`. [Request guide](https://api-docs.clarity.io/v2/measurements/report-request.html#how-to-request-and-retrieve-reports), [polling guide](https://api-docs.clarity.io/v2/measurements/report-request-poll.html), [organization helper](../../R/Download_HelperClarity.R#L418) and [single-device helper](../../R/Download_HelperClarity.R#L187).

The monthly exporter and instant report both call the organization helper. If Clarity returns multiple files, later files' measurements are omitted. The monthly exporter can still append `COMPLETED` for that month if the partial data passes downstream processing. Rerunning that month would hit the existing log guard. These downstream effects were traced in source. [Monthly downloader](../../R/Download_Clarity.R#L191), [completion write](../../R/Download_Clarity.R#L237), [rerun guard](../../R/Download_Clarity.R#L156) and [instant report](../../R/Report_GenerateClarity.R#L154).

## Offline reproduction

On 2026-12-11 (America/New_York), R 4.4.2 executed the current helpers from a temporary copy of baseline `cf59390`, with synthetic API responses and file contents. The run exited 0 with the existing startup locale warnings. The example exercises retrieval, the polling loop, and the downstream row bind in isolation. [Script](show_historical_retrieval.R) and [output](example-run.txt).

| Mocked scenario | Observed behavior |
| --- | --- |
| Successful report lists two files with one hourly reading in each | Both helpers fetch only the first file and return only the 00:00 reading. The 01:00 reading is missing. |
| Provider returns `failed` with a message | The organization helper warns and returns the string `EmptyData`. The downstream row binder rejects it because it expects tabular input. |
| Provider still reports `in-progress` after 50 polls | The poller falls through with `NULL`. The organization helper then raises a generic R error when it checks the missing status. |

```powershell
$f07Scratch = Join-Path ([System.IO.Path]::GetTempPath()) ('RCommunityAirSensor-F07-' + [guid]::NewGuid())
New-Item -ItemType Directory -Path $f07Scratch -ErrorAction Stop | Out-Null
Copy-Item -LiteralPath 'R/Download_HelperClarity.R' -Destination $f07Scratch -ErrorAction Stop
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F07/show_historical_retrieval.R (Join-Path $f07Scratch 'Download_HelperClarity.R')
```

## Decision

On 2026-12-11 the user confirmed that downloading the first URL is intended. The approved change adds a console note with the Clarity polling guide, warns when multiple URLs are present, and makes failures explicit. [Resolution](RESOLUTION.md).
