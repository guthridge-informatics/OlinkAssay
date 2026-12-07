# concat

Concatenate or combine two existing OlinkAssay objects.

## Usage

``` r
concat(x, y, ...)
```

## Arguments

- x:

  First object to combine

- y:

  Second object

- batch_correction_method:

  method to use in performing batch correction. See
  [batchCorrection](https://guthridge-informatics.github.io/OlinkAssay/reference/batchCorrection.md)
  for details. Default: NULL

## Details

Generally, an OlinkAssay object should initially be created from each
run plate separately so that the factors required for batch correction
are appropriately calculated. Using `concat` to combine the objects
ensures that those factors are retained and, if "median" or "global
median" are passed to `batch_correction_method`, used to correct the
ExtNPX values.
