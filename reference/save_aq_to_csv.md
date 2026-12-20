# Save PurpleAir sensor data to CSV

Saves a PurpleAir sensor data frame to a CSV file using the package
naming convention.

## Usage

``` r
save_aq_to_csv(
  sensorId,
  tb,
  owner,
  shortcode,
  average,
  foldername,
  current_date,
  file_prefix = "PA",
  file_suffix = "_PM25-atm-alt-T-H"
)
```

## Arguments

- sensorId:

  Character or numeric sensor identifier.

- tb:

  Data frame or tibble to save.

- owner:

  Character string for the sensor owner name.

- shortcode:

  Character string for the sensor short code.

- average:

  Character string describing the averaging interval.

- foldername:

  Character string specifying the destination folder path.

- current_date:

  Date object used to derive the filename date range.

- file_prefix:

  Character string used at the start of the exported filename.

- file_suffix:

  Character string used before the `.csv` extension.

## Value

NULL. Called for side effects.

## Details

Uses the previous month boundaries derived from `current_date` to build
the output filename. When `tb` is `NULL`, the function writes a small
error file instead of the data table.

## Error handling

Writes a small CSV containing an error message when `tb` is `NULL`.
