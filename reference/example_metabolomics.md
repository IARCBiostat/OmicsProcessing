# Synthetic untargeted LC-MS metabolomics dataset (matched case-control)

A synthetic untargeted LC-MS metabolomics dataset structured as a 1:1
matched case-control study with interspersed pooled QC samples. It is
designed to demonstrate the modular processing workflow (missingness
filtering, PCA + LOF outlier removal,
[`log1p()`](https://rdrr.io/r/base/Log.html) transformation, hybrid RF +
LCMD imputation, SERRF normalisation, run-order distribution plotting,
and retention-time feature clustering) as well as matched case-control
handling in
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md).

## Usage

``` r
data(example_metabolomics)
```

## Format

A data frame with 216 rows and 41 variables (11 metadata columns and 30
`mass@rt` feature columns):

- `sample_id`: Character sample identifier (`"sQC_01"`–`"sQC_36"` for QC
  samples, `"Sample_001"`–`"Sample_180"` for study samples).

- `sample_type`: Character sample type (`"sQC"` for pooled QC samples,
  `"Sample"` for study samples).

- `is_qc`: Logical indicator for QC samples.

- `batch`: Factor with 3 levels (`"Batch1"`–`"Batch3"`).

- `plate`: Factor with 6 levels (`"Plate1"`–`"Plate6"`, two plates per
  batch).

- `run_order`: Integer acquisition/injection order (`1` to `216`).

- `case_status`: Integer case indicator (`1` = case, `0` = control) for
  study samples; `NA` for QC samples.

- `case_control_match`: Character matched pair identifier
  (`"Pair_01"`–`"Pair_90"`, one case and one control per pair) for study
  samples; `NA` for QC samples.

- `center`: Factor study centre (`"C1"`–`"C3"`) for study samples; `NA`
  for QC samples.

- `sex`: Factor (`"F"`, `"M"`) for study samples; `NA` for QC samples.

- `age`: Numeric age in years for study samples; `NA` for QC samples.

- `mass@rt` columns: 30 numeric raw-intensity feature columns named in
  `"mass@rt"` format, including high-missingness features (\>55% NA),
  moderate MAR/MNAR missingness, run-order drift, batch/plate shifts,
  and co-eluting RT clusters.

## Details

Reproducible generation code is implemented in
[`build_omics_synthetic()`](https://iarcbiostat.github.io/OmicsProcessing/reference/build_omics_synthetic.md)
and invoked in `data-raw/example_data.R`.

## See also

[`build_omics_synthetic()`](https://iarcbiostat.github.io/OmicsProcessing/reference/build_omics_synthetic.md),
[example_proteomics](https://iarcbiostat.github.io/OmicsProcessing/reference/example_proteomics.md)
