# Exclude samples with excessive missingness

Excludes samples (rows) from a feature data frame (`df`) whose
proportion of missing values exceeds `missing_pct_sample`.

## Usage

``` r
exclude_samples(df, missing_pct_sample = NULL)
```

## Arguments

- df:

  A data frame of feature data only (samples in rows with sample IDs as
  rownames, features in columns).

- missing_pct_sample:

  Numeric threshold in `[0, 1]` for sample missingness exclusion (e.g.,
  `0.2` for 20%).

## Value

A list containing:

- df:

  The filtered data frame with excluded samples removed (preserving
  rownames).

- id_samples_exclude:

  A character vector of the rownames of samples that were excluded.
