# Remove outliers (optionally stratified) using PCA + LOF

Wrapper around
[`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
with conveniences:

- Select a subset of columns (`target_cols`)

- Exclude QC rows from outlier detection

- Temporarily impute missing values (`"half-min-value"` or `"median"`)
  for detection

- Apply detection independently within user-defined strata (`strata`)

- Scale features to unit variance before PCA by default
  (`scale_pca = TRUE`)

## Usage

``` r
remove_outliers(
  df,
  target_cols = NULL,
  is_qc = NULL,
  method = c("pca-lof-overall"),
  impute_method = NULL,
  restore_missing_values = TRUE,
  return_ggplots = FALSE,
  strata = NULL,
  scale_pca = TRUE
)
```

## Arguments

- df:

  A data.frame with features in columns and samples in rows.

- target_cols:

  Character vector of column names, a single regular expression string,
  or `NULL` (all columns), resolved via
  [`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md).

- is_qc:

  Logical vector (length `nrow(df)`, no `NA`s) marking QC rows to
  exclude from detection. Defaults to all `FALSE`.

- method:

  Character; currently supports `"pca-lof-overall"` (default behavior).

- impute_method:

  `NULL` (default), `"half-min-value"`, or `"median"`. When set, missing
  values in `target_cols` are temporarily imputed – by default **within
  each stratum**; if any stratum has a target column entirely `NA`,
  imputation is performed **globally** on non-QC rows (see Missing-data
  policy). Use `"median"` for log-transformed, NPX, signed, or
  MAR-missing data where half-minimum imputation is inappropriate.

- restore_missing_values:

  Logical; if `TRUE`, original `NA`s in `target_cols` are restored after
  filtering.

- return_ggplots:

  Logical; if `TRUE`, returns named lists of per-stratum PCA pair plots
  (`plot_samples_outlier`) and standalone PC1 vs PC2 scatter plots
  (`plot_samples_outlier_pc1_pc2`).

- strata:

  `NULL` (default), a single column name in `df`, or an external vector
  of length `nrow(df)`. When provided, outlier detection is run
  independently within each stratum (QC rows excluded within the
  stratum).

- scale_pca:

  Logical; passed to
  [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md).
  Defaults to `TRUE` so features are scaled to unit variance before PCA
  and high-intensity features do not dominate the leading PCs. Set to
  `FALSE` only if unscaled covariance PCA is explicitly desired.

## Value

A list with:

- df_filtered:

  `df` with detected outlier rows removed (QC rows always retained).

- plot_samples_outlier:

  If `return_ggplots = TRUE`, a named list of PCA pair plots per
  stratum; otherwise `NULL`.

- plot_samples_outlier_pc1_pc2:

  If `return_ggplots = TRUE`, a named list of standalone PC1 vs PC2
  scatter plots per stratum; otherwise `NULL`.

- excluded_ids:

  Character vector of row names removed (union across strata).

## Details

### Stratification

Set `strata` to:

- `NULL` (default) to run detection once over all non-QC rows, or

- a single column name in `df`, or

- an external vector (length `nrow(df)`) to group samples.

Outlier detection is performed **independently within each stratum** on
non-QC rows (QC rows are always excluded from detection but retained in
the output). Strata with fewer than 5 non-QC samples are skipped (no
outliers removed for that stratum). For strata with `5 <= n <= 30`
non-QC samples,
[`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
dynamically restricts `bigutilsr::LOF(seq_k)` to values strictly smaller
than `n`.

### Missing-data policy

- If `impute_method = NULL` and any `target_cols` contain missing values
  among non-QC rows, the function **errors** and lists the affected
  columns with counts. Enable `impute_method = "half-min-value"` (for
  strictly positive raw intensities with left-censored missingness),
  `impute_method = "median"` (for log-transformed, Olink NPX,
  negative-valued, or MAR data), or resolve missingness beforehand.

- If `impute_method` is `"half-min-value"` or `"median"`:

  - The function first checks for target columns that are **entirely
    `NA` across all non-QC rows**. If any exist, it **errors** (a
    temporary imputation value cannot be computed).

  - It then checks, **per stratum**, for target columns that are
    entirely `NA` **within that stratum**. If any are found, a
    **warning** is emitted listing the affected strata and columns, and
    **temporary imputation is applied on the whole non-QC dataset
    (ignoring stratification)**, while outlier detection still runs
    **per stratum** as requested.

- After outlier removal, if `restore_missing_values = TRUE`, the
  original `NA`s in `target_cols` are restored in the returned data.

## Behaviour change

From version 1.4.0, features are scaled to unit variance before PCA by
default (`scale_pca = TRUE`). Versions up to 1.3.1 ran PCA on centred
but unscaled data. The same input can therefore give a different set of
excluded samples than it did under earlier versions. Set
`scale_pca = FALSE` to reproduce results from version 1.3.1 or earlier.

## Examples

``` r
set.seed(1)
df <- data.frame(
  f1 = c(stats::rlnorm(39, 4, 0.2), 5000, stats::rlnorm(40, 4, 0.2)),
  f2 = c(stats::rlnorm(39, 4, 0.2), 5000, stats::rlnorm(40, 4, 0.2)),
  batch = rep(c("A", "B"), each = 40)
)
rownames(df) <- paste0("s", seq_len(nrow(df)))

# 1) No stratification
res1 <- remove_outliers(
  df,
  target_cols = c("f1", "f2"),
  impute_method = "half-min-value"
)

# 2) Stratify by a column in df
res2 <- remove_outliers(
  df,
  target_cols = c("f1", "f2"),
  strata = "batch",
  impute_method = "half-min-value"
)

# 3) Stratify by an external vector
my_strata <- rep(c("G1", "G2"), each = 40)
res3 <- remove_outliers(
  df,
  target_cols = c("f1", "f2"),
  strata = my_strata,
  impute_method = "median"
)

# 4) Stratum with all-NA target columns -> triggers global temporary imputation (warning)
# \donttest{
df2 <- data.frame(
  f1 = c(1, 2, 3, NA, NA, NA),
  f2 = c(2, 3, 4, NA, NA, NA),
  batch = c("A", "A", "A", "B", "B", "B")
)
rownames(df2) <- paste0("s", seq_len(nrow(df2)))
remove_outliers(
  df2,
  target_cols = c("f1", "f2"),
  strata = "batch",
  impute_method = "half-min-value"
)
#> Warning: 
#> 
#> Detected strata with columns entirely missing among non-QC rows. Applying temporary imputation on the whole non-QC dataset (ignoring stratification). Affected strata and columns:
#> strat : columns
#>   - B: f1, f2
#> $df_filtered
#>    f1 f2 batch
#> s1  1  2     A
#> s2  2  3     A
#> s3  3  4     A
#> s4 NA NA     B
#> s5 NA NA     B
#> s6 NA NA     B
#> 
#> $plot_samples_outlier
#> NULL
#> 
#> $plot_samples_outlier_pc1_pc2
#> NULL
#> 
#> $excluded_ids
#> character(0)
#> 
# }
```
