# Create New Folder Directory

Creates a new folder directory with optional root path specification.
Uses recursive creation to build nested directory structures.

## Usage

``` r
create_new_folder(folderPath, root_path = NULL)
```

## Arguments

- folderPath:

  Character string specifying the folder path to create

- root_path:

  Character string specifying root directory (default: current working
  directory)

## Value

Invisibly returns the result of
[`dir.create()`](https://rdrr.io/r/base/files2.html) when creating a
directory, or `NULL` when the path already exists.

## Details

If root_path is NULL, uses current working directory as base. Creates
nested directories recursively if they don't exist.
