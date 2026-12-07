# olink_lvl1

Level 1 QC

## Usage

``` r
olink_lvl1(
  olink_files,
  proj_names,
  KitLot_info,
  PCLot_info,
  SCLot_info,
  NCLot_info,
  proj_dir = NULL
)
```

## Arguments

- olink_files:

  Output from
  [`olink_reader()`](https://guthridge-informatics.github.io/OlinkAssay/reference/olink_reader.md).
  A list with two members:

  1.  `"data"`: a named list of
      [`tibbles`](https://tibble.tidyverse.org/reference/tibble.html)
      containing Olink data

  2.  `"manifest"`: a named list of
      [`tibbles`](https://tibble.tidyverse.org/reference/tibble.html)
      containing manifest data

- proj_names:

  Character vector with the projects the data is associated with

- KitLot_info:

  Lot number for the Olink Explore HT Kit used for the run

- PCLot_info:

  Lot number for Plate Control used for the Olink Explore HT run

- SCLot_info:

  Unknown

- NCLot_info:

  Lot number for Negative Control used for Olink Explore HT run

- proj_dir:

  path to where the files should be saved in the standard data package
  output format
