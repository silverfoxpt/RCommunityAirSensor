# Duplicate and combine data groups

Create combined data groupings (with and without PurpleAir/reference
stations) used by analysis reports. This function preserves the original
behaviour but centralises the combination logic.

## Usage

``` r
duplicate_data(dataCompFile)
```

## Arguments

- dataCompFile:

  A list-like object that contains `Day`, `Hour`, `PurpleAirDay`,
  `PurpleAirHour`, `DayReference`, `HourReference`, `Info`,
  `PurpleAirInfo`, `ReferenceInfo` elements.

## Value

The modified `dataCompFile` list with additional combined entries.
