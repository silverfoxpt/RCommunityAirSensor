# Concentrate weekly Qualtrics responses into structured lists

This function collects weekly Qualtrics response artifacts recorded in
the weekly log, loads the associated question descriptions and processed
responses, and returns a named list containing personnel and response
summaries used by downstream reporting functions.

## Usage

``` r
qualtrics_concentrate_data_from_responses_weekly(
  current_date = Sys.Date(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- current_date:

  Date object used to determine the start of the week. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- upload_root_folder:

  Character. Root folder for the log, saved responses and snapshots.
  Defaults to the environment variable `UPLOAD_ROOT_FOLDER`.

## Value

A named list with elements: `PersonnelInfo`, `Responsed`, `Unresponsed`,
`QuestionDesc`, `RawResponses`, `WeeklyShortlist`.

## Details

**Run:**

1.  Determine the week start using `current_date`.

2.  Read the weekly log and select the latest response/description
    artifacts.

3.  Load processed responses, question descriptions and the personnel
    snapshot for the month of `current_date`.

4.  Join answers back to personnel by `DeviceID` and `Email`.

## Error handling

Returns `NULL` when the current week has no saved responses or the
selected week's report has already been sent. Earlier weeks require
saved response and question files and a monitor snapshot for the month
of `current_date`.

## See also

[`qualtrics_generate_weekly_report`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_generate_weekly_report.md)
