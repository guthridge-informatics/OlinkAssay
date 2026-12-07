# median_correction

This function takes either global or plate control median frames and
applies differences

## Usage

``` r
median_correction(.data, ...)

# S3 method for class 'tbl_df'
median_correction(.data, medians)

# S3 method for class 'list'
median_correction(.data, medians)
```

## Arguments

- .data:

  [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or list
  of `tibbles` with Olink data

- medians:

  [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
  three columns

  1.  OlinkID

  2.  Median

  3.  Variance

  4.  PlateRef

  Generally best to just use the output from
  [`ctrl_ref()`](https://guthridge-informatics.github.io/OlinkAssay/reference/ctrl_ref.md)
  or
  [`global_ref()`](https://guthridge-informatics.github.io/OlinkAssay/reference/global_ref.md).
