# Complete modular workflow

## Overview

The modular workflow lets you compose individual processing functions to
suit your study design and analytical platform. It is designed primarily
for **untargeted LC-MS metabolomics** data with interspersed pooled QC
samples, run-order drift, left-censored and random missingness, and
co-eluting `"mass@rt"` features.

This vignette walks through the complete sequence from raw intensities
to clustered, normalised features in one place. Each step links to its
dedicated module vignette for deeper parameter guidance and edge-case
examples:

1.  **Filter by missingness** —
    [`filter_by_missingness()`](https://iarcbiostat.github.io/OmicsProcessing/articles/data-filtering.md)
2.  **Detect & remove sample outliers** —
    [`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/articles/outlier-removal.md)
3.  **Log-transform intensities** —
    [`log1p()`](https://iarcbiostat.github.io/OmicsProcessing/articles/log-transformation.md)
4.  **Impute missing values (RF + LCMD)** —
    [`hybrid_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/articles/hybrid-imputation.md)
5.  **Correct drift & batch effects (SERRF)** —
    [`normalise_SERRF()`](https://iarcbiostat.github.io/OmicsProcessing/articles/serrf-normalisation.md)
6.  **Inspect before/after run-order profiles** —
    [`plot_omics_distributions()`](https://iarcbiostat.github.io/OmicsProcessing/articles/plot-omics-distributions.md)
7.  **Cluster co-eluting features by retention time** —
    [`cluster_features_by_retention_time()`](https://iarcbiostat.github.io/OmicsProcessing/articles/feature-clustering.md)

## Preparing the example data

All modular functions operate directly on a single flat data frame where
rows are samples (study samples plus pooled QC rows) and columns contain
sample metadata alongside numeric feature columns.

We use the built-in untargeted LC-MS metabolomics dataset
(`example_metabolomics`): 216 rows (180 study samples in 90 matched
case-control pairs + 36 pooled `"sQC"` samples across 3 batches and 6
plates) and 30 raw positive-intensity features named in `"mass@rt"`
format:

``` r

library(OmicsProcessing)

data("example_metabolomics")
df <- example_metabolomics

dim(df)
#> [1] 216  41
table(df$batch, df$sample_type)
#>         
#>          Sample sQC
#>   Batch1     60  12
#>   Batch2     60  12
#>   Batch3     60  12
```

## Step 1: Filter by missingness

Remove features and non-QC samples exceeding 50% missingness using
iterative filtering. QC rows (`is_qc = TRUE`) are excluded from
missingness calculations and always retained in the output. See [Data
filtering](https://iarcbiostat.github.io/OmicsProcessing/articles/data-filtering.md)
for filtering order options (`"iterative"`, `"simultaneous"`,
`"col_then_row"`, `"row_then_col"`).

``` r

df_filtered <- filter_by_missingness(
  df,
  row_thresh = 0.5,
  col_thresh = 0.5,
  target_cols = "@",
  is_qc = grepl("^sQC", df$sample_type),
  filter_order = "iterative"
)

dim(df_filtered)
#> [1] 211  37
```

## Step 2: Detect and remove outlier samples

Detect outlying non-QC samples in unit-variance scaled PCA space
(`scale_pca = TRUE`, the default so high-intensity peaks do not dominate
PC1) using Local Outlier Factor (LOF), temporarily imputing missing
values with half the column minimum (`"half-min-value"`, appropriate
here because raw LC-MS peak intensities are strictly positive; use
`impute_method = "median"` for log-transformed or signed data) and
restoring original `NA`s afterward. Because `example_metabolomics` has
batch offsets before normalisation, stratifying by `"batch"` identifies
within-batch outliers cleanly. See [Outlier
removal](https://iarcbiostat.github.io/OmicsProcessing/articles/outlier-removal.md)
for PCA + LOF diagnostics, `scale_pca`, and unstratified vs stratified
options.

> **Behaviour change in version 1.4.0.** Scaled PCA is a new default;
> versions up to 1.3.1 used unscaled PCA, so the excluded samples can
> differ after upgrading. Pass `scale_pca = FALSE` to reproduce earlier
> results.

``` r

outliers <- remove_outliers(
  df_filtered,
  target_cols = "@",
  is_qc = grepl("^sQC", df_filtered$sample_type),
  strata = "batch",
  method = "pca-lof-overall",
  impute_method = "half-min-value",
  restore_missing_values = TRUE,
  return_ggplots = FALSE
)

df_clean <- outliers$df_filtered
outliers$excluded_ids
#> [1] "89"  "102" "177" "214"
dim(df_clean)
#> [1] 207  37
```

## Step 3: Log-transform features

Apply [`log1p()`](https://rdrr.io/r/base/Log.html) across all
`"mass@rt"` feature columns to reduce right-skewness while handling
zeros safely. See [Log
transformation](https://iarcbiostat.github.io/OmicsProcessing/articles/log-transformation.md)
for details.

``` r

df_clean <- df_clean %>%
  dplyr::mutate(dplyr::across(tidyselect::contains("@"), log1p))
```

## Step 4: Hybrid imputation (RF + LCMD)

Impute missing values in non-QC samples by fitting Random Forest
([`run_rf_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_rf_imputation.md))
and feature-wise Left-Censored Missing Data
([`run_lcmd_imputation()`](https://iarcbiostat.github.io/OmicsProcessing/reference/run_lcmd_imputation.md)),
selecting RF for features with scale-invariant out-of-bag NRMSE below
`oobe_threshold = 0.5` ($`R^2_{\text{OOB}} > 0.75`$) and LCMD otherwise.
QC rows are excluded from model fitting via `is_qc`. See [Hybrid
imputation](https://iarcbiostat.github.io/OmicsProcessing/articles/hybrid-imputation.md)
for QC imputation strategies and engine control options.

> **Behaviour change in version 1.4.0.** Routing now uses NRMSE with a
> default threshold of `0.5` (previously raw MSE with `0.1`), and LCMD
> is applied feature by feature. To reproduce results from version 1.3.1
> or earlier, pass `oob_metric = "mse"`, `oobe_threshold = 0.1` and
> `control_LCMD = list(mode = "overall")`; see [Hybrid
> imputation](https://iarcbiostat.github.io/OmicsProcessing/articles/hybrid-imputation.html#reproducing-results-from-version-1.3.1-or-earlier).

``` r

set.seed(42)

imp_res <- hybrid_imputation(
  df_clean,
  target_cols = "@",
  is_qc = grepl("^sQC", df_clean$sample_type),
  method = "RF-LCMD",
  oobe_threshold = 0.5,
  control_RF = list(verbose = FALSE)
)
#> Running missForest::missForest in sequential mode (parallelize = 'no').

df_imputed <- imp_res$hybrid_rf_lcmd
table(method_used = ifelse(imp_res$oob < 0.5, "RF", "LCMD"))
#> method_used
#> LCMD   RF 
#>   12   14
```

## Step 5: Batch and drift normalisation with SERRF

Normalise technical run-order drift and batch/plate shifts using SERRF
trained on pooled QC samples within each batch (`strata_col = "batch"`).
Because Step 3 transformed intensities onto the
[`log1p()`](https://rdrr.io/r/base/Log.html) scale, we use
`scale_mode = "additive"` (use the default `"multiplicative"` on
strictly positive raw intensities) and `exclude_rt_window = 0.05` to
prevent co-eluting isotopes/adducts from leaking biological variance
into drift predictions. See [SERRF
normalisation](https://iarcbiostat.github.io/OmicsProcessing/articles/serrf-normalisation.md)
for tuning and sample-size guidance ([Fan et al.,
2019](https://doi.org/10.1021/acs.analchem.8b05592)).

``` r

df_normalised <- normalise_SERRF(
  df_imputed,
  target_cols = "@",
  is_qc = grepl("^sQC", df_imputed$sample_type),
  strata_col = "batch",
  scale_mode = "additive",
  exclude_rt_window = 0.05
)
#> Warning: `normalise_SERRF()` received N = 207 total rows (< 500). SERRF was
#> developed for large-scale cohorts (N >= 500; Fan et al., 2019, Anal. Chem.
#> 91(5):3590-3596, https://doi.org/10.1021/acs.analchem.8b05592); on smaller
#> cohorts RF models may overfit pooled QCs. Verify generalisation with held-out
#> QC cvRSD.
#> 1 out of 26 features normalised ( 4 %)
#> 3 out of 26 features normalised ( 12 %)
#> 5 out of 26 features normalised ( 19 %)
#> 7 out of 26 features normalised ( 27 %)
#> 9 out of 26 features normalised ( 35 %)
#> 11 out of 26 features normalised ( 42 %)
#> 13 out of 26 features normalised ( 50 %)
#> 15 out of 26 features normalised ( 58 %)
#> 17 out of 26 features normalised ( 65 %)
#> 19 out of 26 features normalised ( 73 %)
#> 21 out of 26 features normalised ( 81 %)
#> 23 out of 26 features normalised ( 88 %)
#> 25 out of 26 features normalised ( 96 %)
#> 26 out of 26 features normalised ( 100 %)
```

## Step 6: Visual check before and after normalisation

Inspect a random sample of three features across run order before and
after SERRF normalisation with
[`plot_omics_distributions()`](https://iarcbiostat.github.io/OmicsProcessing/reference/plot_omics_distributions.md)
(note that it returns the plot invisibly, so assign and print `p`). See
[Normalisation plot
comparison](https://iarcbiostat.github.io/OmicsProcessing/articles/plot-omics-distributions.md)
for progressive plotting layers and interpretation tips.

``` r

target_cols <- resolve_target_cols(df_normalised, "@")

set.seed(1)
sample_features <- sample(target_cols, 3)

p <- plot_omics_distributions(
  df = df_imputed,
  df_comp = df_normalised,
  target_cols = sample_features,
  run_order = "run_order",
  is_qc = "is_qc",
  batch = "batch",
  plate = "plate",
  title = "Before normalisation",
  title_comp = "After normalisation"
)
p
```

![](modular-workflow_files/figure-html/step6-plot-1.png)

## Step 7: Cluster co-eluting features by retention time

Group features with similar retention times (`rt_height = 0.07`) and
summarise highly correlated co-eluting features (e.g., adducts or
isotopes) into synthetic PC1 representatives while excluding QC rows
from the output. See [Feature
clustering](https://iarcbiostat.github.io/OmicsProcessing/articles/feature-clustering.md)
for both `"correlations"` and `"scores"` summarisation methods.

``` r

clusters <- cluster_features_by_retention_time(
  df = df_normalised,
  target_cols = "@",
  is_qc = grepl("^sQC", df_normalised$sample_type),
  rt_height = 0.07,
  method = "correlations",
  cut_height = 0.26,
  corr_thresh = 0.75
)

dim(clusters$clustered_df)
#> [1] 171  30
clusters$representatives_map
#> $`SynthFeat@1`
#> [1] "145.061@1.20" "146.064@1.22" "167.043@1.24"
#> 
#> $`SynthFeat@2`
#> [1] "203.053@2.50" "204.056@2.52" "225.035@2.53"
#> 
#> $`SynthFeat@3`
#> [1] "181.071@3.80" "203.054@3.83"
#> 
#> $`SynthFeat@4`
#> [1] "329.152@7.70" "330.155@7.72" "351.134@7.74"
```

The resulting `clusters$clustered_df` contains study samples with all
metadata columns preserved alongside the final set of normalised,
deduplicated features ready for downstream statistical analysis.
