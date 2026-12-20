# Send weekly Qualtrics reminder email to unresponsive personnel

Sends a reminder distribution for the current weekly survey to personnel
who have not yet responded. The workflow checks the weekly log, builds a
mailing list from the unresponsive participants, sends the reminder
message, and records completion in the weekly log.

## Usage

``` r
qualtrics_send_reminder_email(
  current_date = Sys.Date(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
  library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
  message_id = Sys.getenv("QUALTRICS_REMINDER_MESSAGE_ID"),
  mailing_list_prefix = "Reminder: Weekly mailing list - ",
  email_subject_prefix = "Reminder: Weekly monitor health check survey - week of ",
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- current_date:

  Date used to determine the start of the week. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html). The calendar
  month of this date selects the host workbook.

- upload_root_folder:

  Character string specifying the root upload folder. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- qualtrics_api_key:

  Character string containing the Qualtrics API key. Defaults to
  `Sys.getenv("QUALTRICS_API_KEY")`.

- directory_id:

  Character string containing the Qualtrics directory ID. Defaults to
  `Sys.getenv("QUALTRICS_DIRECTORY_ID")`.

- library_id:

  Character string containing the Qualtrics library ID. Defaults to
  `Sys.getenv("QUALTRICS_LIBRARY_ID")`.

- message_id:

  Character string containing the reminder message ID. Defaults to
  `Sys.getenv("QUALTRICS_REMINDER_MESSAGE_ID")`.

- mailing_list_prefix:

  Character string used to name the reminder mailing list. Defaults to
  `"Reminder: Weekly mailing list - "`.

- email_subject_prefix:

  Character string used as the reminder email subject prefix. Defaults
  to `"Reminder: Weekly monitor health check survey - week of "`.

- base_url:

  HTTPS origin for mailing-list, contact and distribution requests.
  Defaults to `https://usf.az1.qualtrics.com`.

## Value

NULL. Called for side effects: sends a reminder and writes the weekly
log entry.

## Details

**Run:**

1.  **Validation**: Checks the upload folder structure and required
    Qualtrics credentials.

2.  **Log check**: Reads the weekly log and skips execution if the
    survey response has not been retrieved or if the reminder was
    already sent.

3.  **Survey lookup**: Retrieves the survey id from the weekly
    `CreateSurvey` log entry.

4.  **Participant filtering**: Loads the processed response file and
    derives the unresponsive personnel list.

5.  **Mailing list creation**: Creates a Qualtrics mailing list for the
    unresponsive participants.

6.  **Distribution**: Sends the reminder distribution using the
    configured message and survey.

7.  **Logging**: Writes a `SendReminder` entry to the weekly log.

**Data processing details:**

- Uses the latest retrieved weekly response file recorded in the weekly
  log.

- Checks that response file against the current calendar month's
  workbook snapshot to find recipients.

- Uses the survey ID recorded for the selected week. If everyone on the
  selected roster responded, records `SendReminder` without sending a
  message.

**File structure:**


    [upload_root_folder]/CSV/Exports/QualtricsWeeklyLog.csv
    [upload_root_folder]/CSV/QATimeshift/
    [upload_root_folder]/CSV/Qualtrics/Weekly/

## Error handling

The function stops with informative messages if required credentials are
missing, the upload folder structure is invalid, the weekly survey
creation log entry cannot be found, or the response file name is missing
from the weekly log.

## See also

[`get_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_weekly_log.md),
[`get_first_save_data_from_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_first_save_data_from_weekly_log.md),
[`get_unresponsed_personnel_list`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_unresponsed_personnel_list.md),
[`create_and_add_contact_from_personnel_list`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_and_add_contact_from_personnel_list.md),
[`distribute_qualtrics_survey`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/distribute_qualtrics_survey.md),
[`write_to_weekly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_weekly_log.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_send_reminder_email()
qualtrics_send_reminder_email(
  qualtrics_api_key = "<REDACTED_API_KEY>",
  directory_id = "<REDACTED_DIRECTORY_ID>",
  library_id = "<REDACTED_LIBRARY_ID>",
  message_id = "<REDACTED_MESSAGE_ID>"
)
} # }
```
