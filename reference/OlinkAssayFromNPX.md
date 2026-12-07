# OlinkAssayFromNPX

Convert data from an NPX parquet file to an
[`OlinkAssay`](https://guthridge-informatics.github.io/OlinkAssay/reference/OlinkAssay.md)
object

## Usage

``` r
OlinkAssayFromNPX(
  npxData,
  colData = NULL,
  assay_tables = c("Count", "ExtNPX", "PCNormalizedNPX", "NPX"),
  extra_metadata = NULL,
  verbose = FALSE,
  ...
)
```

## Arguments

- npxData:

  a [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
  NPX data

- colData:

  a [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
  extra sample metadata to store in the `colData` slot.

- assay_tables:

  A list of columns in `npxData` to store in the `assays` slot.
  (Default: "Count", "ExtNPX", "PCNormalizedNPX", "NPX")

- extra_metadata:

  A named list of items to add to the metadata list

- verbose:

  Should extra information about conversion progress be shown? (Default:
  FALSE)

## Value

an
[`OlinkAssay`](https://guthridge-informatics.github.io/OlinkAssay/reference/OlinkAssay.md)
object
