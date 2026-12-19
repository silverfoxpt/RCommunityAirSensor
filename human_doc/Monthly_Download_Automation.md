# Monthly sensor download automation

Set `AUTOMATIC_DOWNLOAD` for scheduled PurpleAir and Clarity downloads. It
controls what `save_purpleAir_to_csv()` and `save_clarity_to_csv()` do when a
monthly run has failed requests. Both functions finish the remaining requests
and report what failed before applying this setting.

| `AUTOMATIC_DOWNLOAD` | What happens when a request fails |
| --- | --- |
| `AUTO_ACCEPT` | Save available data and record `COMPLETED`. Later runs skip that month, even if every request failed. |
| `AUTO_REJECT` | Leave archive files and the completion log untouched. A later run can retry the month. |
| `MANUAL` | Ask for `Y` or `N` in interactive R. In a non-interactive run, follow `AUTO_REJECT`. |

Use the values exactly as shown. An unset variable defaults to `MANUAL`. On
Windows R, `Sys.setenv(AUTOMATIC_DOWNLOAD = "")` clears the variable. An invalid
setting or an empty `automatic_download` argument stops the download before any
requests. Fully successful downloads save and log as usual in all modes.

For a scheduled job, set the variable in the job's environment or in the
`.Renviron` read by that R session. For example, to leave incomplete months
eligible for retry, add this line to `.Renviron`.

```text
AUTOMATIC_DOWNLOAD=AUTO_REJECT
```

Pass `automatic_download` to override the environment setting for a single
call. The usual API key, folder, and date arguments still apply.

```r
CoAirSensor::save_purpleAir_to_csv(automatic_download = "AUTO_ACCEPT")
CoAirSensor::save_clarity_to_csv(automatic_download = "MANUAL")
```

Completion is recorded in `CSV/Exports/PurpleAirLog.csv` or
`CSV/Exports/ClarityLog.csv` under the upload folder.
