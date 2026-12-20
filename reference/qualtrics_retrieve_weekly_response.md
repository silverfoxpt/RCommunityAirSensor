# Retrieve latest Qualtrics weekly survey responses and save to CSV

This function retrieves the most-recent response per recipient for a
weekly Qualtrics survey (identified from the weekly action log), saves
the full response CSV and a question description CSV to the specified
upload folder, and records the retrieval in the weekly action log.

## Usage

``` r
qualtrics_retrieve_weekly_response(
  current_date = Sys.Date(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- current_date:

  Date used to determine the start of the week. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- upload_root_folder:

  Character path to root upload folder. Defaults to the
  `UPLOAD_ROOT_FOLDER` environment variable.

## Value

NULL (called for side effects: files written and weekly log updated).

## Details

**Run:**

1.  Validate parameters and upload folder

2.  Read the weekly action log and determine the week start

3.  Skip processing if the survey has not been sent that week

4.  Locate the survey ID from the weekly log ("CreateSurvey" entry)

5.  Fetch responses from Qualtrics using the survey ID

6.  Normalize RecipientEmail columns so only one remains

7.  Keep only the latest response per recipient

8.  Save responses and question descriptions to CSV

9.  Record actions in the weekly action log

During package setup,
[`setup_helper()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_helper.md)
saves `QUALTRICS_API_KEY` and `QUALTRICS_BASE_URL`. Restart R after
setup to load the saved settings. Retrieval uses and preserves both
settings.

**Data processing details:**

- When multiple RecipientEmail columns exist, only the first is kept and
  the remaining RecipientEmail columns are removed.

- The function keeps the most recent RecordedDate per RecipientEmail.

## Error handling

The function stops with an informative message if the
`upload_root_folder` does not exist, if the weekly log cannot be read,
or if the survey id cannot be located for the given week. If Qualtrics
returns zero responses, retrieval raises an error and preserves both
saved CSVs and the weekly log for a retry.

## See also

[`get_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_weekly_log.md),
[`get_first_save_data_from_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_first_save_data_from_weekly_log.md),
[`write_to_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_weekly_log.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_retrieve_weekly_response()
qualtrics_retrieve_weekly_response(current_date = as.Date("2025-01-20"),
                                   upload_root_folder = "C:/data/uploads")
} # }
```
