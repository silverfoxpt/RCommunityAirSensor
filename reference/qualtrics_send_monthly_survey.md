# Send Monthly Survey via Qualtrics API

Sends the monthly CAMN monitor Quality Assurance survey to the analyst
mailing list using the Qualtrics API. This is a workflow wrapper that
checks the monthly log, ensures the survey has been created, generates a
mailing list from personnel, distributes the survey, and writes an entry
to the monthly log to prevent duplicate sends.

## Usage

``` r
qualtrics_send_monthly_survey(
  current_date = Sys.Date(),
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
  library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
  message_id = Sys.getenv("QUALTRICS_MESSAGE_ID"),
  base_url = "https://usf.az1.qualtrics.com",
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- current_date:

  Date used to determine the current month. Defaults to Sys.Date().

- qualtrics_api_key:

  Qualtrics API key. Defaults to environment variable
  `QUALTRICS_API_KEY`.

- directory_id:

  Qualtrics directory ID where contacts are created. Defaults to
  `QUALTRICS_DIRECTORY_ID` env var.

- library_id:

  Qualtrics library ID containing the survey message. Defaults to
  `QUALTRICS_LIBRARY_ID` env var.

- message_id:

  Qualtrics message ID to use for distribution. Defaults to
  `QUALTRICS_MESSAGE_ID` env var.

- base_url:

  HTTPS origin for mailing-list, contact and distribution requests.
  Defaults to `https://usf.az1.qualtrics.com`.

- upload_root_folder:

  Root folder for the analyst list and monthly log. Defaults to
  `UPLOAD_ROOT_FOLDER`.

## Value

NULL (invisibly). Side effects: creates mailing lists and triggers
Qualtrics distribution; writes to monthly log.

## Details

**Run:**

1.  Validation: ensures required parameters or environment variables
    exist

2.  Log check: verifies that a "CreateSurvey" entry exists for the
    current month

3.  Duplicate check: skips if a "SendSurvey" entry already exists

4.  Generates a mailing list from the analyst personnel list

5.  Distributes the survey and records the send in the monthly log

**Data processing details:**

- Uses the package's monthly log functions to read and write state

- Delegates contact creation and distribution to helper functions

## Error handling

The function raises an error if required parameters or environment
variables are missing or `MainPersonnel.csv` lists more than one
analyst. It returns silently (invisibly) when the send is not applicable
(survey not created yet or already sent for the month).

## See also

[`get_monthly_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_monthly_log.md),
[`create_and_add_contact_from_personnel_list`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_and_add_contact_from_personnel_list.md),
[`distribute_qualtrics_survey`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/distribute_qualtrics_survey.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_send_monthly_survey()
} # }
```
