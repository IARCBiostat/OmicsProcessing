# Hybrid imputation with RF + LCMD

## Preparing the example data

Hybrid imputation runs on log-transformed data after missingness
filtering, outlier removal, and
[`log1p()`](https://rdrr.io/r/base/Log.html) transformation. Here we
prepare `log_transformed_df` from `example_metabolomics`:

``` r

library(OmicsProcessing)

data("example_metabolomics")
df <- example_metabolomics

filtered_df <- filter_by_missingness(
  df,
  row_thresh = 0.5,
  col_thresh = 0.5,
  target_cols = "@",
  is_qc = grepl("^sQC", df$sample_type),
  filter_order = "iterative"
)

clean_df <- remove_outliers(
  filtered_df,
  target_cols = "@",
  is_qc = grepl("^sQC", filtered_df$sample_type),
  method = "pca-lof-overall",
  impute_method = "half-min-value",
  restore_missing_values = TRUE,
  return_ggplots = FALSE
)$df_filtered

log_transformed_df <- clean_df %>%
  dplyr::mutate(dplyr::across(tidyselect::contains("@"), log1p))

target_cols <- resolve_target_cols(log_transformed_df, "@")
sum(is.na(log_transformed_df[, target_cols]))
#> [1] 354
```

## Hybrid Imputation (Random Forest + LCMD)

``` r

set.seed(42)

imputed_results <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_transformed_df$sample_type),
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  control_RF = list(verbose = FALSE)
)
#> Running missForest::missForest in sequential mode (parallelize = 'no').

imputed_df <- imputed_results$hybrid_rf_lcmd

# Inspect scale-invariant feature-level OOB NRMSE and RF vs LCMD split
round(imputed_results$oob, 3)
#>  145.061@1.20  146.064@1.22  167.043@1.24  203.053@2.50  204.056@2.52 
#>         0.438         0.382         0.473         0.462         0.511 
#>  225.035@2.53  312.118@2.55  181.071@3.80  203.054@3.83  265.112@5.10 
#>         0.425         0.831         0.523         0.605         0.601 
#>  287.094@5.13  194.080@6.40  242.139@6.43  329.152@7.70  330.155@7.72 
#>         0.615         0.781         0.789         0.400         0.555 
#>  351.134@7.74  118.086@0.85  132.102@1.95  156.077@3.15  175.119@4.45 
#>         0.396         0.466         0.292         0.440         0.304 
#>  219.104@5.75  256.170@7.05  284.201@8.35  305.162@9.10  341.108@9.85 
#>         0.890         0.833         0.932         0.994         0.929 
#> 388.245@10.60 
#>         0.825
table(method_used = ifelse(imputed_results$oob < 0.5, "RF", "LCMD"))
#> method_used
#> LCMD   RF 
#>   15   11
sum(is.na(imputed_df[, target_cols]))
#> [1] 0
```

[`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md)
combines two complementary strategies:

- **Random Forest (RF)** via
  [`run_rf_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md)
  ([`missForest::missForest()`](https://rdrr.io/pkg/missForest/man/missForest.html))
  for features that are well-predicted by other variables (low OOB
  NRMSE).
- **Left-Censored Missing Data (LCMD)** via
  [`run_lcmd_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_lcmd_imputation.md)
  (column-wise QRILC / MinProb / MinDet with automatic log-space
  handling for positive right-skewed intensities) for features with
  higher OOB NRMSE.

The function fits RF per feature, converts `missForest`’s per-variable
OOB MSE into scale-invariant per-feature NRMSE (`sqrt(MSE / var_obs)`),
uses `oobe_threshold = 0.5` (corresponding to out-of-bag $`R^2 > 0.75`$)
to decide whether to keep the RF estimate or switch that feature to
LCMD, and returns:

- `hybrid_rf_lcmd`: the combined result (all rows retained; QC rows
  unchanged).
- `rf` / `lcmd`: per-method outputs (all rows retained; QC rows
  unchanged).
- `oob`: scale-invariant per-feature OOB NRMSE values (helpful for
  diagnostics).

See the full reference:
[`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md).

### Reproducing results from version 1.3.1 or earlier

Version 1.4.0 changed three defaults of
[`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md),
so the same data and seed give different values than before unless you
set them back:

|  | Version 1.3.1 and earlier | Version 1.4.0 (default) | To reproduce earlier results |
|----|----|----|----|
| Error used for routing | raw out-of-bag MSE | NRMSE | `oob_metric = "mse"` |
| Threshold default | `0.1` | `0.5` | `oobe_threshold = 0.1`, or the value you used |
| LCMD imputation | whole table via [`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html) | feature by feature | `control_LCMD = list(mode = "overall")` |

With the same random seed, the call below returns the same values as
version 1.3.1. Pass any `control_RF` and `control_LCMD` entries you used
originally.

``` r

set.seed(42) # the seed used in the original analysis

imputed_as_before <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_transformed_df$sample_type),
  oob_metric = "mse",
  oobe_threshold = 0.1,
  control_RF = list(verbose = FALSE),
  control_LCMD = list(mode = "overall")
)
```

Both settings remain valid choices, not only a way to match old output.
Note that with `oob_metric = "mse"` the threshold is in the squared
units of each feature, so it is not comparable across features on
different scales, and that `mode = "overall"` works on the original
scale and can return negative values for raw-scale intensities.

### Handling QC samples with `is_qc`

Rows flagged as `TRUE` by `is_qc` are excluded from the hybrid
imputation calculations. The rationale is that QC samples are repeatedly
measured throughout the laboratory workflow and are intended to capture
technical variability in the measurement process. Excluding them
prevents these rows from influencing the RF and LCMD imputation models
fitted to the biological samples.

If QC samples contain missing values that you also want to impute, there
are two main options.

#### A. Impute QC samples together with the rest of the data

To include all rows in the hybrid imputation process, leave `is_qc` as
`NULL` (or pass `rep(FALSE, nrow(log_transformed_df))`):

``` r

imputed_all <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  is_qc = NULL,
  control_RF = list(verbose = FALSE)
)
#> Running missForest::missForest in sequential mode (parallelize = 'no').

sum(is.na(imputed_all$hybrid_rf_lcmd[, target_cols]))
#> [1] 0
```

#### B. Impute QC samples using only QC sample values

If you want to impute missing values in QC samples separately, using
only information from other QC samples, you can invert the `is_qc`
vector. This excludes all non-QC rows from the imputation calculations
and applies the pipeline only to the QC samples.

Since QC rows in `example_metabolomics` are complete, we introduce a few
missing values into QC rows below to demonstrate QC-only imputation:

``` r

set.seed(1)
df_qc_missing <- log_transformed_df
qc_idx <- which(df_qc_missing$is_qc)
for (col in target_cols[1:5]) {
  df_qc_missing[sample(qc_idx, 3), col] <- NA_real_
}

sum(is.na(df_qc_missing[qc_idx, target_cols]))
#> [1] 15

imputed_qc_results <- hybrid_imputation(
  df_qc_missing,
  target_cols = "@",
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  is_qc = !df_qc_missing$is_qc,
  control_RF = list(verbose = FALSE)
)
#> Running missForest::missForest in sequential mode (parallelize = 'no').

imputed_qc_df <- imputed_qc_results$hybrid_rf_lcmd
sum(is.na(imputed_qc_df[qc_idx, target_cols]))
#> [1] 0
```

### Customising the RF and LCMD controls

You can tweak both engines via `control_RF` and `control_LCMD`:

``` r

my_control_RF <- list(
  parallelize = "no",
  mtry = floor(sqrt(length(target_cols))),
  ntree = 100,
  maxiter = 10,
  variablewise = TRUE,
  verbose = FALSE
)

my_control_LCMD <- list(
  method.MNAR = "QRILC",
  log_transform = "auto"
)

df_rf_lcmd_hybrid <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_transformed_df$sample_type),
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  control_LCMD = my_control_LCMD,
  control_RF = my_control_RF
)
#> Running missForest::missForest in sequential mode (parallelize = 'no').

sum(is.na(df_rf_lcmd_hybrid$hybrid_rf_lcmd[, target_cols]))
#> [1] 0
```

### Parallelising the RF step (`missForest`)

Parallel execution needs **two** entries in `control_RF`: `parallelize`
(`"variables"` or `"forests"`) and `n_cores` above 1. `n_cores` defaults
to `1`, so setting `parallelize` on its own does not run in parallel:

``` r

# Runs sequentially and gives a warning: n_cores was not set
imputed_not_parallel <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_transformed_df$sample_type),
  control_RF = list(parallelize = "variables")
)
#> Warning: `parallelize = "variables"` was requested but `n_cores` is not set
#> to a value above 1, so missForest runs sequentially. Set `n_cores` in
#> `control_RF` to run in parallel, for example `n_cores = 4`.

# Runs in parallel on 4 workers
imputed_parallel_4 <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_transformed_df$sample_type),
  control_RF = list(parallelize = "variables", n_cores = 4)
)
```

> **Behaviour change in version 1.4.0.** In version 1.3.1 and earlier,
> `n_cores` defaulted to all detected cores, so `parallelize` alone was
> enough. The default is now `1` because the detected count is the whole
> machine, which on a shared cluster is more than your job was
> allocated. To get the previous behaviour on your own machine, pass
> `n_cores = parallel::detectCores()`. On a cluster, pass the number of
> cores your job requested, for example
> `n_cores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK"))` under SLURM.

[`run_rf_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md)
registers the workers and releases them when it finishes, including when
the imputation fails. A fuller example:

``` r

ctrl_parallel_RF <- list(
  parallelize = "variables", # or "forests"
  n_cores = 2,
  mtry = floor(sqrt(length(target_cols))),
  ntree = 200,
  maxiter = 10,
  variablewise = TRUE,
  verbose = TRUE
)

imputed_parallel <- hybrid_imputation(
  log_transformed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_transformed_df$sample_type),
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  control_RF = ctrl_parallel_RF
)
```

Guidance:

- Use `parallelize = "variables"` for many features; `"forests"` spreads
  trees instead.
- Keep `ntree` reasonable when parallelising to avoid memory pressure.
- `n_cores` is capped at the number of target columns.
- Parallel runs are not reproducible from a seed. To reproduce a result
  exactly, run sequentially.

Tips:

- Keep `target_cols` explicit when possible for clarity; `"@"` matches
  all `"mass@rt"` feature columns via
  [`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md).
- Inspect `imputed_results$oob` to confirm the RF ↔︎ LCMD split aligns
  with your expectations.
- For very wide matrices, tune `ntree`, `mtry`, or `n_cores` to balance
  runtime and stability.
