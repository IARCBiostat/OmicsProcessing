# Run Random Forest Imputation with Optional Parallelization

This function performs missing value imputation using the `missForest`
package on a subset of columns in a data frame. Column selection can be
explicit or based on a regular expression, using
[`resolve_target_cols`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md)
internally.

## Usage

``` r
run_rf_imputation(df, target_cols, control_RF = list())
```

## Arguments

- df:

  A data frame containing the data to be imputed. Only non-QC rows
  should be passed here.

- target_cols:

  A character vector of column names or a regex string to identify
  columns to impute.

- control_RF:

  A named list of additional or overriding arguments passed to
  [`missForest::missForest()`](https://rdrr.io/pkg/missForest/man/missForest.html).
  Also supports an internal control argument `n_cores` (numeric, default
  `1L`), used to determine parallelism when `parallelize` is not `"no"`.

  Accepted entries include (see
  [`missForest::missForest`](https://rdrr.io/pkg/missForest/man/missForest.html)
  for details):

  `mtry`

  :   Number of variables randomly sampled at each split.

  `ntree`

  :   Number of trees to grow.

  `maxiter`

  :   Maximum number of imputation iterations.

  `parallelize`

  :   Character string: "no", "variables", or "forests". Enables
      parallelization.

  `variablewise`

  :   Logical. If TRUE (default), per-feature out-of-bag error is
      computed and returned as scale-invariant NRMSE.

  `verbose`

  :   Logical. If TRUE, progress messages are printed.

  `replace`

  :   Logical. Whether sampling of observations is done with
      replacement.

  `classwt`, `cutoff`, `strata`, `sampsize`, etc.

  :   Other optional arguments passed to
      [`randomForest::randomForest`](https://rdrr.io/pkg/randomForest/man/randomForest.html).

  `n_cores`

  :   (Internal) Number of CPU cores to use if `parallelize` is not "no"
      (default `1L`). Removed before calling `missForest()`.

## Value

A list with three components:

- imputed:

  A data frame of the same shape as the input subset, with imputed
  values.

- oob:

  A named numeric vector of scale-invariant per-feature out-of-bag
  normalised root mean squared errors (`NRMSE = sqrt(MSE / var_obs)`)
  derived from `missForest`'s per-variable OOB MSE when
  `variablewise = TRUE`. Values of `0` indicate zero OOB error (or no
  missing values in that feature); `NA` indicates the OOB error could
  not be computed (e.g., zero-variance observed column).

- oob_mse:

  A named numeric vector of the raw per-feature out-of-bag errors as
  returned by `missForest` (the mean squared error for numeric features
  when `variablewise = TRUE`). This is the value that `oob` held in
  version 1.3.1 and earlier.

## Details

The function supports optional parallel execution via `missForest`'s
`parallelize` argument. Parallel execution needs both `parallelize`
(`"variables"` or `"forests"`) and `n_cores` above 1 in `control_RF`.
`n_cores` defaults to `1`, so setting `parallelize` alone runs
sequentially and gives a warning. In version 1.3.1 and earlier,
`n_cores` defaulted to all detected cores.

## See also

[`missForest`](https://rdrr.io/pkg/missForest/man/missForest.html),
[`resolve_target_cols`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md),
`register_cluster`, `unregister_cluster`

## Examples

``` r
if (FALSE) { # \dontrun{
df <- data.frame(a = c(1, NA, 3), b = c(4, 5, NA))

# Default imputation on selected columns
run_rf_imputation(df, target_cols = c("a", "b"))

# Use regex to select columns and customize RF parameters
run_rf_imputation(
    df,
    target_cols = "^a|b$",
    control_RF = list(ntree = 200, mtry = 1, parallelize = "variables", n_cores = 2)
)
} # }
```
