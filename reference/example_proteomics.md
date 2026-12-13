# Synthetic Olink-style proteomics dataset (case-cohort)

A synthetic targeted proteomics dataset modelled on an Olink case-cohort
study (random subcohort plus additional incident cases). It is designed
to demonstrate the semi-automated
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
pipeline, including feature and sample missingness filtering,
limit-of-detection (LOD) imputation, rank-based inverse normal
transformation, PCA + LOF outlier exclusion, and linear mixed-model
plate/batch correction without matched case-control pair dropping.

## Usage

``` r
data(example_proteomics)
```

## Format

A data frame with 210 rows and 48 variables (8 metadata columns and 40
UniProt protein columns):

- `sample_id`: Character sample identifier (`"PROT_001"`–`"PROT_210"`).

- `subcohort`: Logical indicator for membership in the random subcohort
  (`140` `TRUE`, `70` `FALSE`).

- `case_status`: Integer incident case indicator (`90` cases total: `20`
  inside the subcohort and `70` outside; `120` non-cases).

- `batch`: Factor with 3 levels (`"Batch1"`–`"Batch3"`).

- `plate`: Factor with 6 levels (`"Plate1"`–`"Plate6"`, two plates per
  batch).

- `center`: Factor study centre (`"C1"`–`"C3"`).

- `sex`: Factor (`"F"`, `"M"`).

- `age`: Numeric age in years.

- UniProt columns: 40 numeric Olink NPX-scale protein columns named by
  UniProt accession (e.g., `P01375`, `P05231`), including
  high-missingness proteins (\>55% NA), left-censored below-LOD
  missingness, plate/batch shifts, and 3 injected sample outliers.

## Details

Reproducible generation code is implemented in
[`build_omics_synthetic()`](https://iarcbiostat.github.io/OmicsProcessing/reference/build_omics_synthetic.md)
and invoked in `data-raw/example_data.R`.

## See also

[`build_omics_synthetic()`](https://iarcbiostat.github.io/OmicsProcessing/reference/build_omics_synthetic.md),
[example_metabolomics](https://iarcbiostat.github.io/OmicsProcessing/reference/example_metabolomics.md)
