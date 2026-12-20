# Read Reference Site Information from Tracking File

Extracts reference station information from CAMNMonitorTracking.xlsx.
Processes ReferenceSiteData sheet for air quality reference stations.

## Usage

``` r
read_reference_info_from_monitor_tracking(
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")
)
```

## Arguments

- records_folder:

  Folder containing CAMNMonitorTracking.xlsx. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

## Value

Tibble containing reference site information with standardized columns

## Details

Reads from ReferenceSiteData sheet and standardizes column names.
Filters out rows with missing datasource IDs and adds type
classification.

## Examples

``` r
if (FALSE) { # \dontrun{
reference_sites <- read_reference_info_from_monitor_tracking()
} # }
```
