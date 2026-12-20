# Setup Standard Folder and File Structure

Creates a standardized folder structure for air sensor data management
and initializes required CSV files with appropriate column headers. If
folders already exist, they will be ignored (no error thrown). If CSV
files already exist, they will not be overwritten.

## Usage

``` r
setup_folder_and_file_structure(
  directory,
  create_analysis_report_folder = TRUE
)
```

## Arguments

- directory:

  Character string. The base directory where the folder structure should
  be created.

- create_analysis_report_folder:

  Logical. Create `CSV/Analysis-Report` under `directory`. Defaults to
  `TRUE`. The monthly analysis renderer also creates its output folders
  as needed.

## Value

NULL (invisible). Function is called for its side effects.

## Examples

``` r
if (FALSE) { # \dontrun{
setup_folder_and_file_structure("C:/MyProject")
} # }
```
