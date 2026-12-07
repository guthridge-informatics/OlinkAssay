# generate_performance_report

Generate a QC performance report for a Olink HT project.

## Usage

``` r
generate_performance_report(
  olink_assay,
  project_name = "Science Project",
  correction_procedure = "median",
  output_dir = here::here(),
  report_name = "assay_performance_report.pdf",
  template_file = NULL
)
```

## Arguments

- project_name:

  title to give the report

- correction_procedure:

  description to use in the report for the batch correction procedure

- output_dir:

  path to where the report should be output

- report_name:

  name to give the output report

- template_file:

  path to Quarto qmd file to use for report.

## Value

Nothing, but writes a PDF named `report_name` to `output_dir`

## Examples

``` r
if (FALSE) { # \dontrun{
generate_performance_report(
   olink_assay = here::here("olink_assay.RDS"),
   project_name = "Science Fair Project",
   correction_procedure = "Median correction",
   output_dir = "/home/user/reports",
   report_name = "assay_performance_report.pdf"
 )
} # }
```
