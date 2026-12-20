# Save Clarity sensor data to CSV file

Exports Clarity air quality sensor data to a standardized CSV file
format. Handles null data by creating error files and uses standardized
naming convention.

## Usage

``` r
save_clarity_aq_to_csv(
  sensorId,
  tb,
  owner,
  shortcode,
  average,
  foldername,
  current_date
)
```

## Arguments

- sensorId:

  Character string of the sensor/device ID

- tb:

  Data frame containing the sensor data to save

- owner:

  Character string identifying the sensor owner

- shortcode:

  Character string with the site short code

- average:

  Character string specifying aggregation period ("Daily", "Hourly")

- foldername:

  Character string path to output directory

- current_date:

  Date object used to determine file naming dates

## Value

NULL.

## Details

File naming convention:
YYYYMMDD-YYYYMMDD_CN_sensorId-owner_shortcode_average.csv Where CN
stands for Clarity and dates represent the data period.
