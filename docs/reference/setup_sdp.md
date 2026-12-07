# setup_sdp

Setup a SDP hierarchical file structure

## Usage

``` r
setup_sdp(path)
```

## Arguments

- path:

  from in which to create the SDP hierarchy

## Value

Nothing, but at `path`, produces a structure matching that as defined in
the OlinkHT Standard Data Package, e.g.

     .
     └── SDP/
        ├── Level_1/
        │   ├── plate1.parquet
        │   ├── plate2.parquet
        │   └── manifest.xlsx
        ├── Level_2
        └── code

## Examples

``` r
if (FALSE) { # \dontrun{
tmp_path <- withr::local_tempfile()
setup_sdp(path = tmp_path)
} # }
```
