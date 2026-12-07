# optimize_spread

Optimization function for spread after n_neighbor parameter has been
fixed, by default this function uses min_dist of 0.1

## Usage

``` r
optimize_spread(
  .data,
  groups,
  n_neighbor,
  min_dist = 0.1,
  min = 1,
  max = 15,
  step = 1
)
```
