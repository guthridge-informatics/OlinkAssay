# OlinkAssay

An S4 class to represent data from one or more Olink HT assays

## Slots

- `assays`:

  a
  [`SimpleList`](https://rdrr.io/pkg/S4Vectors/man/SimpleList-class.html)
  of feature-by sample
  [`DataFrames`](https://rdrr.io/pkg/S4Vectors/man/DataFrame-class.html).
  Must have "Count", "ExtNPX", "NPX" data

- `rowData`:

  [`DataFrame`](https://rdrr.io/pkg/S4Vectors/man/DataFrame-class.html)
  with feature metadata

- `colData`:

  [`DataFrame`](https://rdrr.io/pkg/S4Vectors/man/DataFrame-class.html)
  with sample metadata

- `metadata`:

  list with assay-level metadata. Data is retained per-plate/run.
  Per-plate assay means are stored here under "AssayMedians" and
  "GlobalMedians"
