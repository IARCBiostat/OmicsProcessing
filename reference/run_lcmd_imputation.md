# Run LCMD Imputation (Feature-Wise)

Performs feature-wise (column-wise) left-censored missing data (LCMD)
imputation on a `samples x features` data frame. Each feature column is
imputed independently from its own lower tail via QRILC
([`imputeLCMD::impute.QRILC()`](https://rdrr.io/pkg/imputeLCMD/man/impute.QRILC.html)),
column-wise `"MinProb"`, or column-wise `"MinDet"`, avoiding both
sample-vs-feature orientation mismatches and cross-feature scale
contamination.

## Usage

``` r
run_lcmd_imputation(df, target_cols, control_LCMD = list())
```

## Arguments

- df:

  A data frame containing the data to impute (rows = samples, columns =
  features).

- target_cols:

  A character vector of column names (or regex) to be imputed.

- control_LCMD:

  A named list of optional arguments:

  `mode`

  :   `"column-wise"` (default) imputes each feature independently as
      described above. `"overall"` passes the whole table to
      [`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html)
      with every missing value treated as left-censored, which is the
      method used in version 1.3.1 and earlier. See the section on
      imputation modes.

  `method.MNAR`

  :   MNAR imputation method. With `mode = "column-wise"`: `"QRILC"`
      (default), `"MinProb"`, or `"MinDet"`. With `mode = "overall"`:
      any method accepted by
      [`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html).

  `method.MAR`

  :   Used only with `mode = "overall"`, where it is forwarded to
      [`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html).
      With `mode = "column-wise"` it has no effect and a warning is
      issued if it is supplied.

  `tune.sigma`

  :   Numeric SD scaling factor for QRILC / column-wise MinProb (default
      `0.3`). Column-wise mode only.

  `q`

  :   Lower-tail quantile used by `"MinProb"` / `"MinDet"` (default
      `0.01`). Column-wise mode only.

  `log_transform`

  :   One of `"auto"` (default), `"always"`, or `"never"` controlling
      log-space imputation for strictly positive right-skewed features.
      Column-wise mode only.

  With `mode = "overall"`, any further entries accepted by
  [`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html)
  are forwarded to it.

## Value

A data frame of the same shape, column names, and row names as the
selected subset of `df`, with missing values imputed.

## Details

When `log_transform = "auto"` (default), strictly positive, right-skewed
raw-intensity features (or strictly positive features where native-scale
QRILC would draw non-positive values) are automatically imputed on the
natural-log scale and back-transformed with
[`exp()`](https://rdrr.io/r/base/Log.html), guaranteeing strictly
positive imputed intensities below the feature's lower tail.

## Imputation modes

Two modes are available through `control_LCMD$mode`.

`"column-wise"` (the default from version 1.4.0) imputes each feature
from its own lower tail and can work on the log scale, so strictly
positive intensities never receive non-positive values.

`"overall"` is the method used in version 1.3.1 and earlier. The whole
table is passed to
[`imputeLCMD::impute.MAR.MNAR()`](https://rdrr.io/pkg/imputeLCMD/man/impute.MAR.MNAR.html)
on its original scale. On raw-scale intensities this can produce
negative values. Use it to reproduce results obtained with version 1.3.1
or earlier: with the same data, options and random seed, it returns the
same values.
