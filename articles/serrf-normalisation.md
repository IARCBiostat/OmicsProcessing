# Batch correction using SERRF

## Preparing the example data

SERRF normalisation requires complete (imputed), numeric feature data
with interspersed QC samples. Here we prepare `imputed_df` from
`example_metabolomics` by applying
[`filter_by_missingness()`](https://iarcbiostat.github.io/OmicsProcessing/reference/filter_by_missingness.md),
[`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md),
[`log1p()`](https://rdrr.io/r/base/Log.html), and
[`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md):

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

log_df <- clean_df %>%
  dplyr::mutate(dplyr::across(tidyselect::contains("@"), log1p))

imputed_df <- hybrid_imputation(
  log_df,
  target_cols = "@",
  is_qc = grepl("^sQC", log_df$sample_type),
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  control_RF = list(verbose = FALSE)
)$hybrid_rf_lcmd
#> Running missForest::missForest in sequential mode (parallelize = 'no').
```

## Batch correction using Systematic Error Removal using Random Forest (SERRF)

Because `imputed_df` is on the
[`log1p()`](https://rdrr.io/r/base/Log.html) scale, we pass
`scale_mode = "additive"` (use the default
`scale_mode = "multiplicative"` for strictly positive raw peak
intensities). We also pass `exclude_rt_window = 0.05` so co-eluting
isotopes/adducts of the same compound are excluded from each feature’s
SERRF predictor set:

``` r

out_serrf <- normalise_SERRF(
  imputed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", imputed_df$sample_type),
  strata_col = "batch",  # omit to treat all samples as one stratum
  scale_mode = "additive",
  exclude_rt_window = 0.05
)
#> Warning: `normalise_SERRF()` received N = 209 total rows (< 500). SERRF was
#> developed for large-scale cohorts (N >= 500; Fan et al., 2019, Anal. Chem.
#> 91(5):3590-3596, https://doi.org/10.1021/acs.analchem.8b05592); on smaller
#> cohorts RF models may overfit pooled QCs. Verify generalisation with held-out
#> QC cvRSD.
#> 1 out of 26 features normalised ( 4 %)
#> 3 out of 26 features normalised ( 12 %)
#> 5 out of 26 features normalised ( 19 %)
#> 7 out of 26 features normalised ( 27 %)
#> 9 out of 26 features normalised ( 35 %)
#> 11 out of 26 features normalised ( 42 %)
#> 13 out of 26 features normalised ( 50 %)
#> 15 out of 26 features normalised ( 58 %)
#> 17 out of 26 features normalised ( 65 %)
#> 19 out of 26 features normalised ( 73 %)
#> 21 out of 26 features normalised ( 81 %)
#> 23 out of 26 features normalised ( 88 %)
#> 25 out of 26 features normalised ( 96 %)
#> 26 out of 26 features normalised ( 100 %)
```

We can verify the reduction in technical variability by comparing the
standard deviation across pooled QC samples before and after SERRF
normalisation:

``` r

feature_cols <- resolve_target_cols(out_serrf, "@")
qc_rows <- grepl("^sQC", out_serrf$sample_type)

qc_sd_before <- apply(imputed_df[qc_rows, feature_cols], 2, sd)
qc_sd_after <- apply(out_serrf[qc_rows, feature_cols], 2, sd)

summary_df <- data.frame(
  median_qc_sd_before = round(median(qc_sd_before), 4),
  median_qc_sd_after = round(median(qc_sd_after), 4),
  pct_reduction = round(100 * (1 - median(qc_sd_after) / median(qc_sd_before)), 1)
)
summary_df
#>   median_qc_sd_before median_qc_sd_after pct_reduction
#> 1              0.5892             0.0915          84.5
```

Because in-sample QC dispersion can be optimistic when Random Forests
overfit pooled QCs on smaller cohorts, you can also evaluate
out-of-sample generalisation using 5-fold 80%/20% held-out QC
cross-validation
([`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md),
or pass `return_diagnostics = TRUE` to
[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)):

``` r

cv_diag <- evaluate_serrf_cvrsd(
  imputed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", imputed_df$sample_type),
  strata_col = "batch",
  scale_mode = "additive",
  exclude_rt_window = 0.05,
  n_folds = 5L
)
cv_diag$summary
#>   median_raw_qc_rsd median_cv_qc_rsd median_raw_qc_sd median_cv_qc_sd
#> 1        0.07251502       0.01523399        0.5891927       0.1206168
#>   median_raw_d_ratio median_cv_d_ratio n_folds qc_train_frac scale_mode
#> 1          0.6930311           0.21497       5           0.8   additive
```

This evaluation repeats the whole normalisation once per fold, so with
the default five folds it takes about five times as long as
[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
itself.

`return_diagnostics = TRUE` runs the same evaluation from inside
[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).
Two things change when you use it: the call takes about six times as
long, and it returns a **list** instead of a data frame, so the
normalised data is in `$df_normalised`:

``` r

res <- normalise_SERRF(
  imputed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", imputed_df$sample_type),
  strata_col = "batch",
  scale_mode = "additive",
  exclude_rt_window = 0.05,
  return_diagnostics = TRUE
)

normalised_df <- res$df_normalised # the normalised data frame
res$diagnostics$summary            # the same summary as cv_diag$summary
```

[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
models unwanted technical variation using QC samples within each
batch/stratum and applies SERRF normalisation to the specified feature
columns. Use `target_cols` to select features by name or regular
expression (resolved via
[`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md)),
and supply a logical `is_qc` flag for each row. See the reference:
[`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md).

### Input requirements

- `strata_col`: provide the batch/strata column when it exists; if you
  omit it, a dummy single-level stratum is created so all samples are
  treated as one batch. If supplied, it is coerced to a factor (no NAs).
- `is_qc` is a logical vector the same length as `nrow(df)`; ensure
  every batch has enough QC samples for the SERRF model.
- All `target_cols` must be numeric and **contain no NA values** (impute
  beforehand).
- At least 2 target features are required. If `num_screen_SERRF`
  (default `10`) exceeds the number of other target features, it is
  capped to that number with a warning; lower it explicitly when testing
  on a small feature subset to avoid the warning.

### Sample size, stratum power, and degenerate-ion recommendations

- **Cohort and stratum size ([Fan et al.,
  2019](https://doi.org/10.1021/acs.analchem.8b05592)):** SERRF was
  designed for large-scale untargeted metabolomics studies (typically
  $`N \ge 500`$ total injections with regular pooled QC injections).
  Each stratum strictly requires at least 2 QC samples and 2 non-QC
  study samples; in addition,
  [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  warns whenever any stratum has `< 8` QCs or `< 5` study samples
  **and** whenever total `nrow(df) < 500` (as in the compact synthetic
  `example_metabolomics` dataset above). On smaller cohorts, evaluate
  generalisation with held-out QC cross-validation rather than in-sample
  QC variability alone.
- **Scale mode (`scale_mode`):** use `"multiplicative"` (default) for
  strictly positive raw intensities and `"additive"` for
  `log1p`/`log2`-transformed or signed features (multiplicative mode
  warns if any feature contains values `<= 0`).
- **Co-eluting degenerate-ion exclusion (`feature_group`,
  `exclude_rt_window`):** on unclustered untargeted LC-MS peak tables, a
  compound’s own $`^{13}\text{C}`$ isotopes, adducts, and fragments
  co-elute and correlate strongly ($`r \ge 0.90`$) in both QC and
  biological samples, which can leak biological variation into SERRF
  drift predictions. Pass `feature_group` or `exclude_rt_window > 0`
  (auto-parsed from `"mass@rt"` names or supplied via `feature_rt`) to
  exclude co-eluting predictors. A named `feature_group` is matched to
  the feature columns by name; if some features have no entry, they are
  treated as ungrouped and a warning lists them, so check that the names
  match your column names exactly.

### Tuning and tips

- `num_screen_SERRF` (default `10`) controls how many correlated
  features are screened per target; increase cautiously if you have many
  features and stable QC coverage.
- `num_threads` defaults to `1L` to avoid oversubscribing shared
  HPC/SLURM allocations; increase explicitly when running on dedicated
  multi-core nodes.
- **Seeds.** With a numeric `seed` (default `0`) the result is
  repeatable, does not depend on column order, and leaves your session’s
  random-number state as it was. With `seed = NULL` the function uses
  and advances the session’s stream, so repeated calls differ; call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) first to repeat
  one.

> **Behaviour change in version 1.4.0.** Versions up to 1.3.1 called
> `set.seed(seed)` and left the session in that state. A later unseeded
> step in the same script can therefore give different numbers after
> upgrading; give that step its own seed. For a given `seed`, the
> normalised values also differ slightly from versions up to 1.3.1, by
> about as much as choosing a different seed. - Inspect before/after QC
> variability or run-order plots with
> [`plot_omics_distributions()`](https://iarcbiostat.github.io/OmicsProcessing/articles/plot-omics-distributions.md)
> to verify that batch drift is reduced.

## Reference

- Fan, S., Kind, T., Cajka, T., Hazen, S. L., Tang, W. H. W.,
  Kaddurah-Daouk, R., Irvin, M. R., Arnett, D. K., Barupal, D. K., &
  Fiehn, O. (2019). Systematic Error Removal Using Random Forest for
  Normalizing Large-Scale Untargeted Lipidomics Data. *Analytical
  Chemistry*, 91(5), 3590–3596.
  [doi:10.1021/acs.analchem.8b05592](https://doi.org/10.1021/acs.analchem.8b05592)
