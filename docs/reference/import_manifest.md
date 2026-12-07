# import_manifest

Read in the manifest of samples for an Olink run

## Usage

``` r
import_manifest(
  manifest,
  manifest_sheet = "ManifestBuilder",
  sample_column = "SampleID",
  project_column = "Project",
  additional_columns = NULL
)
```

## Arguments

- manifest:

  path to where Olink run manifest. Manifest must be in excel or
  comma-delimited format.

- manifest_sheet:

  Name of the sheet in the excel file containing the relevant sample
  information. Default: the first sheet.

- sample_column:

  Name of column containing sample names that matches the values in
  `SampleID` in the Olink output. Default = `"SampleID"`

- project_column:

  Name of the column containing the name of the project the sample is
  associated with. Default = `"project"`

- additional_columns:

  Any additional collumns from the manifest that should be carried over
  into later metadata

## Value

A [`"tibble"`](https://tibble.tidyverse.org/reference/tibble.html)
containing only the the `sample_column`, `project_column`, anything in
`additional_columns`

## Examples

``` r
if (FALSE) { # \dontrun{
import_manifest(
   input = "/path/to/data",
   sample_column = `Tube ID`,
   project_column = `Project`,
   additional_columns = c(`Sample Type`)
)
} # }
```
