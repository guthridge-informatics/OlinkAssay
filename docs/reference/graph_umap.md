# graph_umap

graphing pretty umap graph

## Usage

``` r
graph_umap(
  .data,
  groups,
  arrow_size = 0.1,
  pt.size = 0.5,
  arrowtip_size = 2,
  cols = NULL,
  label = FALSE,
  label.size = 15
)
```

## Arguments

- .data:

  three (at least) column table

  1.  UMAP 1

  2.  UMAP 2

  3.  Grouping variable used to color points

- groups:

  what column to suse when plotting

- arrow_size:

  size to give repel arrows

- pt.size:

  size to give arrow points

- arrowtip_size:

  size to draw arro tpis at
