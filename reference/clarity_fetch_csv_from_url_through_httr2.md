# Fetch Clarity data from URL through httr2 request for fixture capture

Downloads CSV data from a Clarity API-provided URL.

## Usage

``` r
clarity_fetch_csv_from_url_through_httr2(clarityURL, clarityReportId = NULL)
```

## Arguments

- clarityURL:

  Character string URL to the CSV data file

- clarityReportId:

  Report ID accepted for compatibility with the historical report
  download callback. The request uses `clarityURL`.

## Value

Data frame with the downloaded data
