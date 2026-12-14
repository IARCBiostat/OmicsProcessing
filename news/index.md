# Changelog

## OmicsProcessing (development version)

### Behaviour change

- [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  no longer changes the session’s random-number state when `seed` is a
  number. Previously it called `set.seed(seed)` and left the session in
  that state, so a later unseeded step in the same script can now give
  different numbers. With `seed = NULL` it draws from and advances the
  session’s stream.
- [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  now derives a separate seed for each feature and batch and sorts
  predictors by name, so the result no longer depends on column order.
  For a given `seed`, values differ slightly from version 1.3.1 and
  earlier, by about as much as choosing a different seed.
- [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  now stops when a stratum has fewer than 2 QC samples or fewer than 2
  study samples, and when `is_qc` or the strata column contains `NA`. It
  warns when a stratum has fewer than 8 QC samples or 5 study samples,
  when the data has fewer than 500 rows, and when the default
  multiplicative mode receives values `<= 0`.
- [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  no longer replaces negative values in signed or log-centred features
  with small positive numbers. Use `scale_mode = "additive"` for such
  data.
- [`calculate_ICC()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC.md)
  and
  [`calculate_ICC_parallel()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC_parallel.md)
  now give one warning listing the features whose ICC is `NA`, grouped
  by reason. Previously
  [`calculate_ICC()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC.md)
  printed a console line per failed feature. ICC values are unchanged.
- [`calculate_ICC()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC.md)
  and
  [`calculate_ICC_parallel()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC_parallel.md)
  now stop when `id_samples` and `id_qc` share a column, list a column
  twice, or refer to a column that is not in the data. Previously a
  shared column was counted both as a sample and as a QC.
- [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md),
  and so `process_data(plate_correction = TRUE)`, now returns samples in
  the order of the input data. Previously they were returned sorted by
  sample ID. Values are unchanged; sort by sample ID to get the earlier
  order.
- [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
  now stops when `listRandom` is empty, or when `HeteroSked` is not one
  of `listRandom`; the latter previously returned all `NA`.
- [`transform_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/transform_data.md)
  and
  [`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
  now skip the log-based transformations when any value is zero, not
  only when values are negative, and give a warning naming the affected
  features. Previously the skip was reported only on the console, and a
  zero produced `NaN` for that feature.
- [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
  and
  [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md)
  now scale features to unit variance before PCA by default (new
  argument `scale_pca = TRUE`). Previously PCA ran on centred but
  unscaled data, so the same dataset can give a different set of
  excluded samples after upgrading. Pass `scale_pca = FALSE` to
  reproduce earlier results. `process_data(outlier = TRUE)` uses the new
  default; pass `process_data(scale_pca = FALSE)` for unscaled PCA.
- `process_data(save = TRUE)` now treats `path_out` and `path_outliers`
  as directories and creates them if needed. Previously the path was
  pasted in front of the file name, so a path without a trailing slash,
  or one used as a file-name prefix (for example `"results/run1_"`), now
  writes to a different location. `path_out` is now required when
  `save = TRUE`, and `path_outliers` defaults to `path_out` instead of
  the working directory. File names and contents are unchanged.
- [`impute_with_half_min()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_with_half_min.md)
  now warns when a column contains negative values, and leaves entirely
  missing columns as `NA` with a warning instead of filling them with
  `Inf`.
  [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md)
  with `impute_method = "half-min-value"` gives the same warning, once
  per call.
- [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md)
  now rejects `NA` entries in `is_qc`.
- [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
  now stops with a clear error when `df` is not a data frame (for
  example a matrix) or has non-numeric columns. Matrix input was never
  documented but happened to work in earlier versions.
- [`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md)
  now routes features on a scale-invariant out-of-bag NRMSE instead of
  the raw MSE, and the default `oobe_threshold` changed from `0.1` to
  `0.5`. The returned `oob` holds NRMSE values.
- [`run_lcmd_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_lcmd_imputation.md),
  and so
  [`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md),
  now imputes each feature on its own (`mode = "column-wise"`), on the
  log scale for strictly positive right-skewed features. Previously the
  whole table was passed to
  [`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html).
- To reproduce
  [`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md)
  results from version 1.3.1 or earlier, use the same seed with
  `oob_metric = "mse"`, `oobe_threshold = 0.1` and
  `control_LCMD = list(mode = "overall")`.
- [`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md)
  now stops with a clear message when `is_qc` contains `NA` or is not
  logical or numeric. A numeric 0/1 indicator is still accepted, as in
  earlier versions.
- [`run_rf_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md):
  `oob` is now NRMSE; the raw MSE is returned as `oob_mse`. `n_cores`
  defaults to `1` (previously all detected cores), so parallel execution
  needs both `parallelize` and `n_cores`. Setting `parallelize` alone
  runs sequentially and gives a warning.
- `impute_data("KNN")` now uses a standardised, distance-weighted KNN
  written in this package instead of
  [`impute::impute.knn()`](https://rdrr.io/pkg/impute/man/impute.knn.html).
- `impute_data("LCMD")` now imputes each feature on its own and treats
  every missing value as left-censored; it no longer separates
  missing-at-random values.
- `impute_data("RF")` now runs sequentially by default (new argument
  `rf_n_cores`); it previously started 7 workers.

### New features

- [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md)
  gains `impute_method = "median"` for log-transformed, Olink NPX,
  negative-valued or missing-at-random data.
- [`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/hybrid_imputation.md)
  gains `oob_metric` (`"nrmse"` or `"mse"`).
- [`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
  gains `scale_pca`, forwarded to
  [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md),
  so the pipeline can run unscaled PCA as in version 1.3.1 and earlier.
- `control_LCMD` gains `mode` (`"column-wise"` or `"overall"`),
  `log_transform`, `tune.sigma` and `q`. Entries that have no effect in
  column-wise mode now give a warning.
- [`impute_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_data.md)
  gains `knn_k`, `lcmd_log_transform` and `rf_n_cores`.
- [`calculate_ICC()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC.md)
  and
  [`calculate_ICC_parallel()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC_parallel.md)
  gain `log_transform` (`"none"`, `"log1p"` or `"log2"`) and `batch`,
  which adjusts for batch as a fixed effect. `batch` must be given in
  the order `c(id_samples, id_qc)`; see the new “Feature reliability
  with the ICC” vignette.
- [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
  accepts a `data_meta_features$Name` that lists only some features, and
  normalises those.
- [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  gains `scale_mode` (`"multiplicative"` or `"additive"`), `num_threads`
  (default `1`), `feature_group`, `feature_rt` and `exclude_rt_window`
  to keep co-eluting features out of a feature’s predictors, and
  `return_diagnostics`.
- New
  [`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md)
  evaluates SERRF on held-out QC samples.

### Bug fixes

- `impute_data("PPCA")` no longer fails.
- Random-forest workers are released even when imputation fails.
- [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
  no longer fails on 5 to 30 samples; fewer than 5 samples are skipped
  with a warning.
- [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
  now respects `verbose = FALSE`.
- [`calculate_ICC_parallel()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC_parallel.md)
  now runs. It previously failed because `%dopar%` was not imported and
  an invalid `foreach` argument was used. One feature that cannot be
  fitted no longer stops the whole run.
- [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
  no longer returns all `NA` for a feature with missing values when
  there are no fixed effects to keep.

## OmicsProcessing 1.3.1

### Behaviour change

- [`unregister_cluster()`](https://iarcbiostat.github.io/OmicsProcessing/reference/unregister_cluster.md)
  now stops the worker processes of the cluster it is given and resets
  the `foreach` backend to sequential execution. Previously the workers
  were left running. A cluster passed to
  [`unregister_cluster()`](https://iarcbiostat.github.io/OmicsProcessing/reference/unregister_cluster.md)
  can no longer be reused afterwards. If the cluster cannot be stopped,
  a warning is issued.
- The package now requires R \>= 4.5.0 (previously declared as R \>=
  2.10). This is the oldest R version on which all dependencies install
  from CRAN.

### Bug fixes

- Parallel random-forest imputation no longer leaves worker processes
  running after it finishes.
- The examples in
  [`?remove_outliers`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md)
  now run.

### Internal

- Added an `R CMD check` GitHub Actions workflow, run on the current R
  release and on the minimum R version declared in `DESCRIPTION`.
- Removed the unused `remotes` import and the `pcpr2` remote.
- Removed legacy development scripts from `inst/`.
- `prepare_df_long()` and `plot_scatter_omics_feature()` are internal
  helpers and no longer have help pages.
- Added unit tests for
  [`build_omics_synthetic()`](https://iarcbiostat.github.io/OmicsProcessing/reference/build_omics_synthetic.md),
  [`generate_labels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/generate_labels.md)
  and cluster registration.

## OmicsProcessing 1.3.0

### Behaviour change

- [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md):
  `impute_method` now defaults to `NULL`, as documented. Previously,
  half-minimum imputation ran by default. If your data contain missing
  values, pass `impute_method = "half-min-value"` to keep the old
  behaviour.

### New features

- [`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md):
  plate correction no longer requires `data_meta_features` and
  `col_features`.
- [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md),
  [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md)
  and
  [`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
  return an additional PC1-vs-PC2 outlier plot,
  `plot_samples_outlier_pc1_pc2`.

### Bug fixes

- [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalise_SERRF.md)
  no longer hangs when `num_screen_SERRF` exceeds the number of
  available predictor features; the value is capped with a warning.
- [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
  no longer fails with a single fixed effect.
- Added missing package dependencies to `DESCRIPTION`.
