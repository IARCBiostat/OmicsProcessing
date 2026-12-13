# Impute missing data in a data frame

This function imputes missing data in a data frame (`df`) using the
specified `imputation_method`. Supported methods include "LOD", "1/5th",
"KNN", "PPCA", "median", "mean", "RF", and "LCMD".

## Usage

``` r
impute_data(
  df,
  df_meta_features = NULL,
  imputation_method = "mean",
  col_features = NULL,
  col_LOD = NULL,
  knn_k = 10L,
  lcmd_log_transform = c("auto", "always", "never"),
  rf_n_cores = 1L
)
```

## Arguments

- df:

  A data frame with missing values to be imputed.

- df_meta_features:

  A data frame containing feature metadata, required for "LOD"
  imputation.

- imputation_method:

  A character string specifying the imputation method. Valid options
  are: "LOD", "1/5th", "KNN", "PPCA", "median", "mean", "RF", "LCMD".

- col_features:

  (Optional) Character name of the column in `df_meta_features`
  containing feature names, required for "LOD" imputation.

- col_LOD:

  (Optional) Character name of the column in `df_meta_features`
  containing the limit of detection (LOD) values, required for "LOD"
  imputation.

- knn_k:

  Positive integer number of nearest neighboring features for
  `imputation_method = "KNN"` (default `10L`). Features are standardized
  before distance calculation, sign-aligned so positively and negatively
  correlated neighbors both contribute, inverse-distance-squared
  weighted, and back-transformed to original units.

- lcmd_log_transform:

  Character string controlling log-space imputation for
  `imputation_method = "LCMD"`: `"auto"` (default; automatically applies
  [`log()`](https://rdrr.io/r/base/Log.html) /
  [`exp()`](https://rdrr.io/r/base/Log.html) for strictly positive
  right-skewed features or when raw QRILC would draw non-positive
  values), `"always"`, or `"never"`.

- rf_n_cores:

  Positive integer number of CPU cores for `imputation_method = "RF"`
  (default `1L`, sequential execution via
  [`run_rf_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md)).
  Values `> 1L` enable variable-level parallelization with guaranteed
  [`on.exit()`](https://rdrr.io/r/base/on.exit.html) cluster cleanup.

## Value

A data frame (`df`) with imputed values.
