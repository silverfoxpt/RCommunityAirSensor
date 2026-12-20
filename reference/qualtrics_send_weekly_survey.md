# Send weekly Qualtrics survey to personnel mailing list

This function prepares and sends the weekly Qualtrics survey created
earlier for the target week. It will:

- check the weekly log for an existing `CreateSurvey` entry for the week
  and skip if not present (survey not created yet)

- skip if a `SendSurvey` entry already exists for the week

- build a mailing list from the personnel list and distribute the survey

## Usage

``` r
qualtrics_send_weekly_survey(
  current_date = Sys.Date(),
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
  library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
  message_id = Sys.getenv("QUALTRICS_MESSAGE_ID"),
  participants = NULL,
  base_url = "https://usf.az1.qualtrics.com",
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- current_date:

  Date used to determine the current week. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html). The calendar
  month of this date selects the default host workbook.

- qualtrics_api_key:

  Qualtrics API key. Defaults to `Sys.getenv("QUALTRICS_API_KEY")`.

- directory_id:

  Qualtrics directory ID for contact lists. Defaults to
  `Sys.getenv("QUALTRICS_DIRECTORY_ID")`.

- library_id:

  Qualtrics library ID that contains the survey. Defaults to
  `Sys.getenv("QUALTRICS_LIBRARY_ID")`.

- message_id:

  Qualtrics message/template ID to use for distribution. Defaults to
  `Sys.getenv("QUALTRICS_MESSAGE_ID")`.

- participants:

  Optional data frame with `FirstName`, `LastName`, and `Email` columns.
  If `NULL`, loads the snapshot for the system date's calendar month
  using
  [`get_weekly_personnel_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_weekly_personnel_list.md).

- base_url:

  HTTPS origin for mailing-list, contact and distribution requests.
  Defaults to `https://usf.az1.qualtrics.com`.

- upload_root_folder:

  Root folder for the personnel snapshot and weekly log. Defaults to
  `UPLOAD_ROOT_FOLDER`.

## Value

Invisibly returns the `surveyId` of the distributed survey when sent,
otherwise `NULL` if skipped.

## Details

**Run:**

1.  **Validation**: Verifies required credentials are provided (or
    available via environment variables).

2.  **Log checks**: Ensures the survey was previously created and not
    already sent this week.

3.  **Participant retrieval**: Loads weekly personnel list (via
    [`get_weekly_personnel_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_weekly_personnel_list.md))
    if not provided.

4.  **Mailing list creation**: Calls
    [`create_and_add_contact_from_personnel_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_and_add_contact_from_personnel_list.md)
    to build contacts.

5.  **Distribution**: Calls
    [`distribute_qualtrics_survey()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/distribute_qualtrics_survey.md)
    to send the message and logs the action.

**Data processing details:**

- The function relies on package-local helper functions for
  reading/writing the weekly log and for constructing the personnel
  list. It does not itself persist copies of participant data.

## Error handling

- The function will stop with an informative error if required
  credentials are missing.

- If helper functions (log or personnel retrieval) return unexpected
  values, the function will stop.

## See also

[`get_weekly_personnel_list`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_weekly_personnel_list.md),
[`create_and_add_contact_from_personnel_list`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_and_add_contact_from_personnel_list.md),
[`distribute_qualtrics_survey`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/distribute_qualtrics_survey.md),
[`write_to_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_weekly_log.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Use environment variables (recommended):
qualtrics_send_weekly_survey()

# Or pass explicit credentials (useful in non-interactive contexts):
qualtrics_send_weekly_survey(
  qualtrics_api_key = "<REDACTED_API_KEY>",
  directory_id = "<REDACTED_DIRECTORY_ID>",
  library_id = "<REDACTED_LIBRARY_ID>",
  message_id = "<REDACTED_MESSAGE_ID>"
)
} # }
```
