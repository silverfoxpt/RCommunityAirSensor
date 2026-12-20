# Check if Standard Folder and File Structure Exists

Checks for the standard folders and required file headers under `CSV` in
the specified directory.

## Usage

``` r
check_folder_and_file_structure(directory, debug = FALSE)
```

## Arguments

- directory:

  Character string. The base directory to check for the folder
  structure.

- debug:

  Logical. If TRUE, prints the first missing folder, file, sheet, or
  column mismatch before returning FALSE.

## Value

Logical. TRUE if the required CSV folders and file headers are present,
FALSE otherwise.

## Examples

``` r
if (FALSE) { # \dontrun{
check_folder_and_file_structure("C:/MyProject")
} # }
```
