# .unique_rowvals

Return the unique number of values in each column

## Usage

``` r
.unique_rowvals(.data)
```

## Arguments

- .data:

  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)

## Value

[`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
with one value per column of `.data` with the number distinct values in
each

## Examples

``` r
if (FALSE) { # \dontrun{
data(mtcars)
.unique_rowvals(mtcars)
} # }
```
