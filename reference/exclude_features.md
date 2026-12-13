# Exclude features with excessive missingness

Excludes features (columns) from a feature data frame (`df`) whose
proportion of missing values exceeds `missing_pct_feature`.

## Usage

``` r
exclude_features(df, missing_pct_feature = NULL)
```

## Arguments

- df:

  A data frame of feature data only (samples in rows, features in
  columns).

- missing_pct_feature:

  Numeric threshold in `[0, 1]` for feature missingness exclusion (e.g.,
  `0.2` for 20%).

## Value

A list containing:

- df:

  The filtered data frame with excluded features removed.

- id_features_exclude:

  A character vector of the names of features that were excluded.
