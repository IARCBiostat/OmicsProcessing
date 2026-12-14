# Evaluate SERRF Normalisation with Held-Out QC Cross-Validation (cvRSD & D-ratio)

Performs Monte Carlo cross-validation on pooled QC samples (default 5
folds, 80% training QCs / 20% held-out validation QCs per stratum) to
evaluate out-of-sample SERRF normalisation quality without in-sample RF
optimism (Fan et al., 2019; Broadhurst et al., 2018).

## Usage

``` r
evaluate_serrf_cvrsd(
  df,
  target_cols = NULL,
  is_qc = NULL,
  strata_col = NULL,
  num_screen_SERRF = 10,
  scale_mode = c("multiplicative", "additive"),
  feature_group = NULL,
  feature_rt = NULL,
  exclude_rt_window = 0,
  n_folds = 5L,
  qc_train_frac = 0.8,
  seed = 0,
  num_threads = 1L
)
```

## Arguments

- df:

  A data frame or tibble.

- target_cols:

  Feature columns to evaluate (resolved via
  [`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md)).

- is_qc:

  Logical vector indicating QC rows (length `nrow(df)`, no `NA`s). Each
  stratum must contain at least 3 QC rows so at least 2 training QCs and
  1 held-out validation QC exist in every fold.

- strata_col:

  Optional column name in `df` containing batch/strata IDs.

- num_screen_SERRF:

  Number of correlated predictor features passed to
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).

- scale_mode:

  `"multiplicative"` (default) or `"additive"`, passed to
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).

- feature_group:

  Optional compound/cluster group vector passed to
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).

- feature_rt:

  Optional retention time vector passed to
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).

- exclude_rt_window:

  Non-negative retention time exclusion window passed to
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).

- n_folds:

  Positive integer number of Monte Carlo CV splits (default `5L`).

- qc_train_frac:

  Numeric fraction in `(0, 1)` of QC rows per stratum used for training
  in each fold (default `0.8`, i.e. 80%/20% split).

- seed:

  A single number (default `0`) for repeatable fold splits and SERRF
  fitting, which leaves the session's random-number state unchanged; or
  `NULL` to draw from and advance the session's stream, so that repeated
  calls differ.

- num_threads:

  Positive integer number of threads passed to
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  (default `1L`).

## Value

A list with two data frames:

- per_feature:

  Data frame with one row per feature and columns: `feature`,
  `raw_qc_rsd`, `cv_qc_rsd`, `raw_qc_mad_rsd`, `cv_qc_mad_rsd`,
  `raw_qc_sd`, `cv_qc_sd`, `raw_d_ratio`, `cv_d_ratio`.

- summary:

  One-row data frame summarising cohort medians across all evaluated
  features (`median_raw_qc_rsd`, `median_cv_qc_rsd`, `median_raw_qc_sd`,
  `median_cv_qc_sd`, `median_raw_d_ratio`, `median_cv_d_ratio`,
  `n_folds`, `qc_train_frac`, `scale_mode`).

## Details

The whole normalisation is fitted once per fold, so the run time is
about `n_folds` times that of a single
[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
call.

In each fold, held-out QC injections are treated as non-QC targets
(`is_qc = FALSE`) during
[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
fitting so the random forest never sees them during training. Held-out
QC dispersion (`cv_qc_rsd`, robust `cv_qc_mad_rsd`, `cv_qc_sd`) and
study-relative dispersion ratio (`cv_d_ratio = SD_QC / SD_sample`) are
compared against raw unnormalised baselines.

## References

Fan, S., Kind, T., Cajka, T., Hazen, S. L., Tang, W. H. W.,
Kaddurah-Daouk, R., Irvin, M. R., Arnett, D. K., Barupal, D. K., &
Fiehn, O. (2019). Systematic Error Removal Using Random Forest for
Normalizing Large-Scale Untargeted Lipidomics Data. *Analytical
Chemistry*, 91(5), 3590–3596.
<https://doi.org/10.1021/acs.analchem.8b05592>

Broadhurst, D., Goodacre, R., Reinke, S. N., Kuligowski, J., Wilson, I.
D., Lewis, M. R., & Dunn, W. B. (2018). Guidelines and considerations
for the use of system suitability and quality control samples in mass
spectrometry assays applied in untargeted clinical metabolomic studies.
*Metabolomics*, 14(6), 72. <https://doi.org/10.1007/s11306-018-1367-3>

## See also

[`normalise_SERRF`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
