# Changelog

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
