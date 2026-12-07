# olink_reader

Setup project directory and import Olink data and manifest

## Usage

``` r
olink_reader(
  input,
  output,
  manifest_sheet = 1,
  sample_column = NULL,
  project_column = NULL
)
```

## Arguments

- input:

  project directory to which `"code"`, `"level 1"`, and `"level 2"`
  files should be written and where the output from NPXExplorer and the
  sample manifests can be found

- output:

  path to where the standard data package directory structure should be
  setup and files written to

- manifest_sheet:

  Name of the sheet in the excel file containing the relevant sample
  information. Default: the first sheet.

- sample_column:

  Name of column containing sample names that matches the values in
  `SampleID` in the Olink output. Default = `"SampleID"`

- project_column:

  Name of the column containing the name of the project the sample is
  associated with. Default = `"project"`

## Value

list with

- `"data"`: a list of
  [`tibbles`](https://tibble.tidyverse.org/reference/tibble.html) with
  the Olink data

- `"manifest"`: a
  [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
  manifest information

## Examples

``` r
if (FALSE) { # \dontrun{
olink_reader(
   input = "path/to/folder/with/manifest/and/parquet/files",
   output = "path/to/output",
   manifest_sheet = "manifest",
   sample_column = "Tube ID",
   project_column = "Project"
)
} # }
```
