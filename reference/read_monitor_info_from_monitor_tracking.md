# Read monitor metadata from the tracking workbook

The `MonitorStatus` sheet of `CAMNMonitorTracking.xlsx` identifies the
monitors eligible for each provider or survey workflow. The function
uses row 2 as the header before applying the selection rules.

## Usage

``` r
read_monitor_info_from_monitor_tracking(
  type,
  listAvailableSensor = NULL,
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")
)
```

## Arguments

- type:

  One of `"Clarity"`, `"PurpleAir"`, or `"Qualtrics"`.

- listAvailableSensor:

  Optional character vector of API IDs. Only matching `DeviceID` rows
  are retained. The default `NULL` keeps all eligible rows.

- records_folder:

  Folder containing CAMNMonitorTracking.xlsx. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

## Value

A tibble with one row per eligible workbook row in workbook order. It
includes `DeviceID` (API ID), `OrgID`, `ShortCode`, `SiteName`, the
sharing setting, and owner. Clarity and PurpleAir results also include
`Type` and `Subtype`. A workbook with no matching rows yields a zero-row
tibble.

## Details

Clarity selects labels beginning with `CN`, API IDs beginning with `D`,
and organization IDs of at least six characters. PurpleAir selects
labels beginning with `PA`, valid four- to six-digit sensor indices, and
a sharing setting containing lowercase `public`. Qualtrics selects
nonempty rows with a short code of at least three characters and the
same sharing rule.

A Clarity or PurpleAir monitor with a short code in the reference-site
sheet is classified as co-located. For the remaining monitors from those
providers, the function checks for `park` in the site name, ignoring
case, to assign park or non-park status.

## See also

[`setup_excel_file()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_excel_file.md),
[`read_reference_info_from_monitor_tracking()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/read_reference_info_from_monitor_tracking.md)

## Examples

``` r
example_records <- system.file("extdata", package = "CoAirSensor", mustWork = TRUE)
monitors <- read_monitor_info_from_monitor_tracking("Clarity", records_folder = example_records)
nrow(monitors)
#> [1] 23
```
