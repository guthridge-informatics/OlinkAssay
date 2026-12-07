# assay

Get assay data for OlinkAssay object

## Usage

``` r
assay(x, ...)

# S4 method for class 'OlinkAssay'
assay(x, i = NULL, withDimnames = TRUE)
```

## Arguments

- x:

  A SummarizedExperiment object or derivative.

- ...:

  For `assay`, arguments in `...` are forwarded to `assays`.

  For `rbind`, `cbind`, `...` contains SummarizedExperiment objects (or
  derivatives) to be combined.

  For other accessors, ignored.

- i:

  name of the assay in `assays(x)` to retreive.

- withDimnames:

  retain row and column names? (Default: TRUE)

## Details

Works the same as that for
[`SummarizedExperiment::assay`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
except that if a value for `i` is not provided, `assay` attempts to
extract the assay named (in decending order) "ExtNPX_Corrected",
"ExtNPX", "PCNormalizedNPX", "Correction", "NPX", "Count"
