# Generate question rows and email logic lists for Qualtrics

Builds the display rows and optional email display logic list from the
personnel-sensor merge used by the package. This function expects
[`get_merge_personnel_sensor_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_merge_personnel_sensor_list.md)
to return a data.frame or tibble with columns `DeviceID`, `Type`,
`SiteName`, and `Email`.

## Usage

``` r
generate_ID_and_email_logics_lists_qualtrics(
  sensorType = NULL,
  getEmailLogics = TRUE,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- sensorType:

  Optional character. Sensor type to filter when calling
  [`get_merge_personnel_sensor_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_merge_personnel_sensor_list.md).

- getEmailLogics:

  Logical. If TRUE, returns a `QuestionLogics` list populated by
  [`create_email_logic_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_email_logic_qualtrics.md).

- root_folder:

  Root folder for the personnel and monitor snapshot. Defaults to
  `UPLOAD_ROOT_FOLDER`.

## Value

A list with elements `QuestionRows` (character vector) and
`QuestionLogics` (list) when requested.
