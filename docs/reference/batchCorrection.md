# batchCorrection

Perform batch correction using per-assay plate assay medians.

## Usage

``` r
batchCorrection(x, ...)
```

## Arguments

- method:

  Method to use when correcting values, either "median" or "global
  median". Generally one should use the "median" methods; "global
  median" is more appropriate for plates where the sample groups were
  not well randomized among wells.

## Details

During import of NPX data or when creating an `OlinkAssay`, we calculate
the assay medians for the plate controls (those with their `SampleType`
labeled as "PLATE_CONTROL") and the assay medians and for all samples
(`SampleType` == "SAMPLE") and store them in the `metadata` slot as
"AssayMedians" and "GlobalMedians", respectively. Here, we use those to
calculate a correction factor: \$\$ Correction\_{assay} =
Median\_{plate} - \frac{\sum\_{}^{plates}median\_{plate}}{n\_{plates}}
\$\$ \$\$ExtNPX\\Corrected = ExtNPX - Correction\_{assay}\$\$ The
corrected values are then stored as "ExtNPX_Corrected" in the assays
slot
