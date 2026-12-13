# check required columns

This function checks for the presence of required columns It verifies
that necessary columns are present based on specified exclusion flags.

## Usage

``` r
data_check(
  data,
  data_meta_features,
  data_meta_samples,
  col_samples,
  col_features = NULL,
  exclusion_extreme_feature = FALSE,
  exclusion_extreme_sample = FALSE,
  missing_pct_feature = NULL,
  missing_pct_sample = NULL
)
```

## Arguments

- data:

  Data frame containing sample data, which must include `col_samples`.

- data_meta_features:

  Optional data frame containing feature metadata, which must include
  `col_features` when `col_features` is supplied.

- data_meta_samples:

  Optional data frame containing sample metadata, which must include
  `col_samples` when provided.

- col_samples:

  Character vector specifying the column name(s) in `data` representing
  sample IDs.

- col_features:

  Character string specifying the column name in `data_meta_features`
  representing feature IDs (optional, only checked if provided).

- exclusion_extreme_feature:

  Logical; if `TRUE`, `missing_pct_feature` must be provided as a
  numeric threshold in `[0, 1]`.

- exclusion_extreme_sample:

  Logical; if `TRUE`, `missing_pct_sample` must be provided as a numeric
  threshold in `[0, 1]`.

- missing_pct_feature:

  Numeric value in `[0, 1]` indicating the acceptable proportion of
  missing data for features (required if `exclusion_extreme_feature` is
  `TRUE`).

- missing_pct_sample:

  Numeric value in `[0, 1]` indicating the acceptable proportion of
  missing data for samples (required if `exclusion_extreme_sample` is
  `TRUE`).

## Value

Logical; `TRUE` if all checks pass, otherwise an error is raised.
