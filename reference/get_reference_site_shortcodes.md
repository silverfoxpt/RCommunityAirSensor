# Get Reference Site Short Codes

Extracts short codes from reference sites for identifying co-located
sensors. Used to dynamically determine which sensors are co-located with
reference stations.

## Usage

``` r
get_reference_site_shortcodes(
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")
)
```

## Arguments

- records_folder:

  Folder containing CAMNMonitorTracking.xlsx. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

## Value

Character vector of short codes from all reference sites

## Details

Reads reference site data and extracts short codes to identify
co-located sensors. This eliminates hardcoded values and ensures
accuracy when reference sites change.
