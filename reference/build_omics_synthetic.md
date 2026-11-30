# Build synthetic omics datasets for workflow examples and vignettes

Creates synthetic datasets for either untargeted LC-MS metabolomics
(matched case-control study) or Olink-style targeted proteomics
(case-cohort study) to demonstrate both the modular workflow and the
semi-automated
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
pipeline in OmicsProcessing. This is the generator used in
`data-raw/example_data.R` to build
[example_metabolomics](https://iarcbiostat.github.io/OmicsProcessing/reference/example_metabolomics.md)
and
[example_proteomics](https://iarcbiostat.github.io/OmicsProcessing/reference/example_proteomics.md).

## Usage

``` r
build_omics_synthetic(type = c("metabolomics", "proteomics"), seed = 42)
```

## Arguments

- type:

  Character string specifying which synthetic dataset to generate:

  - `"metabolomics"` (default): Untargeted LC-MS metabolomics matched
    case-control dataset (216 rows: 36 pooled `"sQC"` samples and 180
    study samples in 90 matched pairs across 3 batches and 6 plates; 30
    raw positive-intensity `"mass@rt"` features with run-order drift,
    batch/plate shifts, MAR/MNAR missingness, 3 non-QC sample outliers,
    and co-eluting RT clusters).

  - `"proteomics"`: Olink-style targeted proteomics case-cohort dataset
    (210 study samples across 3 batches and 6 plates, comprising a
    140-sample subcohort plus 70 additional incident cases; 40 UniProt
    protein features on positive NPX scale with below-LOD missingness,
    plate/batch shifts, biological covariate effects, and 3 sample
    outliers).

- seed:

  Integer random seed (default `42`).

## Value

A `data.frame` with default (`NULL`) row names containing sample
metadata followed by numeric feature columns.

## See also

[example_metabolomics](https://iarcbiostat.github.io/OmicsProcessing/reference/example_metabolomics.md),
[example_proteomics](https://iarcbiostat.github.io/OmicsProcessing/reference/example_proteomics.md)

## Examples

``` r
metab <- build_omics_synthetic("metabolomics", seed = 42)
dim(metab)
#> [1] 216  41

prot <- build_omics_synthetic("proteomics", seed = 42)
dim(prot)
#> [1] 210  48
```
