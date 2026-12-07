# colData

colData

## Usage

``` r
colData(x, ...)

# S4 method for class 'OlinkAssay'
colData(x, withDimnames = TRUE)
```

## Arguments

- x:

  A SummarizedExperiment object or derivative.

- ...:

  For `assay`, arguments in `...` are forwarded to `assays`.

  For `rbind`, `cbind`, `...` contains SummarizedExperiment objects (or
  derivatives) to be combined.

  For other accessors, ignored.

- withDimnames:

  A `logical(1)`, indicating whether the dimnames of the
  SummarizedExperiment object (or derivative) should be applied (i.e.
  copied) to the extracted assays. More precisely, setting
  `withDimnames=FALSE` in the *getter* returns the assays *as-is*
  whereas setting `withDimnames=TRUE` return them with possibly modified
  dimnames.

  See "Top-level dimnames vs assay-level dimnames" section in the
  SummarizedExperiment vignette for more information about this and some
  examples.

  Setting `withDimnames=FALSE` in the *setter* (`assays<-`) is required
  when the dimnames on the supplied assays are not identical to the
  dimnames on the SummarizedExperiment object; it does not influence
  actual assignment of dimnames to assays (they're always stored as-is).

  Note that

        assays(x, withDimnames=FALSE) <- assays(x, withDimnames=FALSE)

  is guaranteed to always work and be a no-op. This is not the case if
  `withDimnames=TRUE` is used or if `withDimnames` is not specified.
