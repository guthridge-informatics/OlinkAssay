# batchCorrectionUMAP

Prepare a UMAP graph from level 2 data to examine the success or failure
of batch correction

## Usage

``` r
batchCorrectionUMAP(x, ...)

# S4 method for class 'OlinkAssay'
batchCorrectionUMAP(
  x,
  assay_name = c("ExtNPX", "ExtNPX_Corrected", "LogProtExp_Raw"),
  exclude_high_variance_assays = FALSE,
  title = NULL
)
```

## Arguments

- x:

  OlinkAssay object containing batch-corrected data

- assay_name:

  column to use for expression data. One of `"ExtNPX"`,
  `"ExtNPX_Corrected"`, `"LogProtExp_Raw"`

- exclude_high_variance_assays:

  should high variance assays be included when calculating the UMAP?
  Default: FALSE

- title:

  title to add to plot

## Value

A ggproto object (e.g. the plot object)
