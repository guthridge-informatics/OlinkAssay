# olink_qc

tallies the number of failed and passed assay and samples per each
96-well plate

## Usage

``` r
olink_qc(.data)
```

## Arguments

- .data:

  [`tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  containing Olink data

## Value

Named list with

1.  `AssayOlinkQC`: table with assay-level quality control counts

2.  `SampleOlinkQC`: table with sample-level quality control counts
