# batch_correction

Main routing function for the batch correction and normalization

## Usage

``` r
batch_correction(.data, ...)

# S3 method for class 'tbl_df'
batch_correction(.data, method = c("median", "global median"))

# S3 method for class 'list'
batch_correction(.data, method = c("median", "global median"))
```

## Arguments

- .data:

  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  with Olink data

- method:

  method to use with performing batch correction one of "median" or
  "global median". (Default: "median")
