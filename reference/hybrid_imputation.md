# Hybrid Imputation: Random Forest + LCMD

Performs hybrid imputation on selected target columns of a data frame by
combining Random Forest (RF) imputation via
[`run_rf_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md)
(`missForest`) and feature-wise left-censored missing data (LCMD)
imputation via
[`run_lcmd_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_lcmd_imputation.md).
Only non-QC rows are imputed. QC rows are excluded from model fitting,
OOB error estimation, and imputation, and are returned unchanged.
Non-target columns are also returned unchanged.

## Usage

``` r
hybrid_imputation(
  df,
  target_cols = NULL,
  is_qc = NULL,
  method = c("RF-LCMD"),
  oobe_threshold = 0.5,
  control_RF = list(),
  control_LCMD = list(),
  oob_metric = c("nrmse", "mse")
)
```

## Arguments

- df:

  A data frame with samples (rows) and features (columns).

- target_cols:

  Character vector of column names, or a single regular expression,
  identifying columns to impute. Only these columns are passed to the RF
  and LCMD imputation routines and only these columns can be modified in
  the returned data frames. Non-target columns are retained but are not
  imputed or used for method selection. If `NULL`, target columns are
  resolved automatically using
  [`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md).

- is_qc:

  A logical vector (length `nrow(df)`, no `NA`s) indicating which rows
  are QC samples. Defaults to all `FALSE`. A numeric indicator is also
  accepted and converted with
  [`as.logical()`](https://rdrr.io/r/base/logical.html), so `0` means
  non-QC and any other number means QC.

- method:

  Imputation strategy to use (currently only `"RF-LCMD"` supported).

- oobe_threshold:

  Positive numeric scalar (default `0.5`, i.e. out-of-bag \\R^2 \>
  0.75\\ when `oob_metric = "nrmse"`). Features whose RF out-of-bag
  error is strictly below this threshold use RF; others use LCMD. The
  threshold is on the scale of `oob_metric`.

- control_RF:

  A named list of control arguments forwarded to
  [`run_rf_imputation`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md)
  (and
  [`missForest::missForest()`](https://rdrr.io/pkg/missForest/man/missForest.html)),
  including internal `n_cores` (default `1L`).

- control_LCMD:

  A named list of control arguments forwarded to
  [`run_lcmd_imputation`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_lcmd_imputation.md),
  supporting `mode` (`"column-wise"`, the default, or `"overall"`),
  `method.MNAR` (`"QRILC"`, `"MinProb"`, or `"MinDet"`), `log_transform`
  (`"auto"`, `"always"`, or `"never"`), `tune.sigma`, and `q`.

- oob_metric:

  Out-of-bag error measure compared with `oobe_threshold`. `"nrmse"`
  (default) uses the scale-invariant per-feature NRMSE. `"mse"` uses the
  raw per-feature mean squared error returned by `missForest`, which is
  in the squared units of each feature; this is the measure used in
  version 1.3.1 and earlier.

## Value

A named list with the following components:

- hybrid_rf_lcmd:

  The fully imputed data frame combining RF and LCMD decisions (all rows
  retained; QC rows returned unchanged).

- rf:

  The RF-imputed data frame in full row and column structure (non-QC
  rows imputed; QC rows returned unchanged).

- lcmd:

  The LCMD-imputed data frame in full row and column structure (non-QC
  rows imputed; QC rows returned unchanged).

- oob:

  A named numeric vector of per-feature out-of-bag errors from RF, on
  the scale chosen by `oob_metric` (NRMSE by default).

## Details

For each target column, the final imputed values are selected according
to the scale-invariant per-feature out-of-bag normalised root mean
squared error (`NRMSE = sqrt(MSE / var_obs)`) from the RF model. Target
columns with RF NRMSE strictly below `oobe_threshold` (default `0.5`,
corresponding to out-of-bag \\R^2 \> 0.75\\) use RF-imputed values,
whereas target columns with RF NRMSE greater than or equal to
`oobe_threshold` (or `NA`) use LCMD-imputed values. Because `oob` is
normalised by observed feature variance, the threshold is invariant to
feature scale and units.

In addition to the hybrid result, the function also returns the complete
RF and LCMD imputed data frames. This allows users to inspect
feature-level method choices, perform sensitivity analyses, compare
alternative imputation strategies, or generate new hybrid imputed data
frames using different OOBE thresholds without rerunning the imputation
procedures.

## Reproducing results from version 1.3.1 or earlier

Version 1.4.0 changed three defaults: features are routed on NRMSE
instead of raw MSE, `oobe_threshold` went from `0.1` to `0.5`, and LCMD
imputation is done feature by feature instead of on the whole table. To
obtain the same values as version 1.3.1 or earlier, use the same random
seed and set


    hybrid_imputation(
      df, target_cols,
      oob_metric     = "mse",
      oobe_threshold = 0.1,   # the previous default; use your own value if you set one
      control_LCMD   = list(mode = "overall")
    )

Any `control_RF` and `control_LCMD` entries used originally must be
passed again.

## See also

[`run_rf_imputation`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md),
[`run_lcmd_imputation`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_lcmd_imputation.md)
