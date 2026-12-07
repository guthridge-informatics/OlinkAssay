# multifile_write

Write multiple files into a list and name them based on the file name
without file extension

## Usage

``` r
multifile_write(.data, file_extension = c("parquet", "csv"), proj_dir = NULL)
```

## Arguments

- .data:

  A named list of
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)

- file_extension:

  Output type: `"parquet"` or `"csv"` (default `"parquet"`)

- proj_dir:

  path to where the files should be saved in the standard data package
  output format

## Value

None

## Details

`multifile_write` encapsulates `import_olink_data` and `import_manifest`
along with creating the directory
