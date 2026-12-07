# vst_to_pca

Use variance stabilized data to detect variables/analytes with above
expected variances

## Usage

``` r
vst_to_pca(.data, exclude = NULL)
```

## Arguments

- .data:

  A sample-by-assay
  [`base::data.frame`](https://rdrr.io/r/base/data.frame.html) or
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  with variance-stablized data

- exclude:

  Assays to ignore when calculating the PCA

## Value

list with:

1.  `data_vst` =
    [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
    with assay mean, variance, predicted variance, and difference score
    above the predicted means

2.  `plot` =
    [`ggplot2::ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
    of mean vs variance with the loess function overlayed
