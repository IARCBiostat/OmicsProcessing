# Log transformation with log1p()

## Preparing the example data

Raw untargeted LC-MS peak intensities are positive and typically
strongly right-skewed, so a log transformation is applied after
missingness filtering and outlier removal before imputation and
normalisation. Here we prepare `clean_df` from `example_metabolomics`:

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
#> # Outlier exclusion using PCA and LOF
```

## Log transformation

``` r

feature_cols <- resolve_target_cols(clean_df, "@")

log_transformed_df <- clean_df %>%
  dplyr::mutate(dplyr::across(
    .cols = tidyselect::all_of(feature_cols),
    .fns = ~ log1p(.x),
    .names = "{.col}"
  ))

# Compare intensity ranges before and after log1p() for the first 3 features
summary(clean_df[, feature_cols[1:3]])
#>   145.061@1.20       146.064@1.22      167.043@1.24     
#>  Min.   :   23.88   Min.   :  606.5   Min.   :   16.94  
#>  1st Qu.:  930.46   1st Qu.: 2133.4   1st Qu.:  773.82  
#>  Median : 1885.31   Median : 4539.7   Median : 1597.92  
#>  Mean   : 2368.15   Mean   : 5741.8   Mean   : 1946.91  
#>  3rd Qu.: 3099.45   3rd Qu.: 7532.9   3rd Qu.: 2431.23  
#>  Max.   :13406.41   Max.   :29702.4   Max.   :11756.53  
#>  NAs    :5          NAs    :6         NAs    :6
summary(log_transformed_df[, feature_cols[1:3]])
#>   145.061@1.20    146.064@1.22     167.043@1.24  
#>  Min.   :3.214   Min.   : 6.409   Min.   :2.887  
#>  1st Qu.:6.837   1st Qu.: 7.666   1st Qu.:6.653  
#>  Median :7.542   Median : 8.421   Median :7.377  
#>  Mean   :7.442   Mean   : 8.344   Mean   :7.266  
#>  3rd Qu.:8.039   3rd Qu.: 8.927   3rd Qu.:7.797  
#>  Max.   :9.504   Max.   :10.299   Max.   :9.372  
#>  NAs    :5       NAs    :6        NAs    :6
```

Apply a natural log transform with a `+ 1` offset across all feature
columns.
[`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md)
resolves feature columns from explicit names or a regular expression
(for example, `"^met_"`, `"feature[0-9]+"`, or `"@"` to match all
`"mass@rt"` feature columns). The resulting `log1p` scaling reduces
skewness, stabilises variance, and moderates the influence of extreme
values without discarding zeros.

### Why use `log1p`?

- Handles zeros gracefully (no need to add a pseudo-count manually).
- Produces smoother distributions that are friendlier for downstream
  modelling and distance-based methods.
- Keeps column naming intact via `.names = "{.col}"`, so you can pass
  the transformed data directly into subsequent pipeline steps without
  renaming.

### Tips for choosing feature columns

- Prefer explicit targets when working with a known subset:
  `resolve_target_cols(clean_df, c("145.061@1.20", "146.064@1.22"))`.
- Use a regular expression for wide matrices:
  `resolve_target_cols(clean_df, "@")` or
  `resolve_target_cols(clean_df, "^145|203")`.
- Ensure feature columns are numeric and non-negative before applying
  [`log1p()`](https://rdrr.io/r/base/Log.html) to avoid unintended
  `NaN`s.
