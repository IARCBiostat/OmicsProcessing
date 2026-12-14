# Feature clustering by retention time

## Preparing the example data

> **Prerequisites:** use **imputed and normalised** data before applying
> RT clustering. This procedure assumes no missing values and benefits
> from stabilised intensity profiles.

Here we prepare `imputed_df` (pre-normalisation) and `normalised_df`
(SERRF-normalised) from `example_metabolomics` by applying missingness
filtering, outlier removal, log transformation, hybrid imputation, and
SERRF normalisation:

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
)$df_filtered %>%
  dplyr::mutate(dplyr::across(tidyselect::contains("@"), log1p))

imputed_df <- hybrid_imputation(
  clean_df,
  target_cols = "@",
  is_qc = grepl("^sQC", clean_df$sample_type),
  method = "RF-LCMD",
  oobe_threshold = 0.1,
  control_RF = list(verbose = FALSE)
)$hybrid_rf_lcmd
#> Running missForest::missForest in sequential mode (parallelize = 'no').

normalised_df <- normalise_SERRF(
  imputed_df,
  target_cols = "@",
  is_qc = grepl("^sQC", imputed_df$sample_type),
  strata_col = "batch"
)
#> Warning: `normalise_SERRF()` received N = 209 total rows (< 500). SERRF was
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

## Cluster features by retention time

[`cluster_features_by_retention_time()`](https://iarcbiostat.github.io/OmicsProcessing/reference/cluster_features_by_retention_time.md)
groups features that elute together based on similar retention times
(RTs), extracted from `"mass@rt"` feature names. It returns a data frame
that includes all non-target metadata columns and unclustered features
**unchanged**, plus **one representative per cluster**. The
`representatives_map` output records which original features each
representative corresponds to. See the function reference for details:
[`cluster_features_by_retention_time()`](https://iarcbiostat.github.io/OmicsProcessing/reference/cluster_features_by_retention_time.md).

The `is_qc` argument excludes QC-designated rows from clustering and
drops them from the returned `clustered_df` so pooled QC profiles do not
bias biological feature correlations. Leave `is_qc = NULL` only if QC
samples have already been removed from `df`.

### How representatives are selected with the `"scores"` method

The `"scores"` method clusters features by RT and selects **one existing
feature per correlated subcluster** based on a user-supplied score
vector. Internally it calls
[`get_features_representatives_based_on_scores()`](https://iarcbiostat.github.io/OmicsProcessing/reference/get_features_representatives_based_on_scores.md).

For each RT-based cluster:

- Single-feature clusters: the feature is returned unchanged.
- Multi-feature clusters: features are subclustered using `corr_thresh`,
  the feature with the **highest score** is selected as the
  representative, and `representatives_map` records all members it
  represents.

### Example 1: Score-based representatives (mean intensity before normalisation)

``` r

target_cols <- resolve_target_cols(normalised_df, "@")
is_qc <- grepl("^sQC", normalised_df$sample_type)

# Use pre-normalisation mean intensities across study samples as scores
scores <- colMeans(imputed_df[!is_qc, target_cols])

res_scores <- cluster_features_by_retention_time(
  df = normalised_df,
  target_cols = target_cols,
  is_qc = is_qc,
  rt_height = 0.07,
  method = "scores",
  corr_thresh = 0.75,
  scores = scores
)

clustered_df <- res_scores$clustered_df     # metadata + unclustered + representatives
rep_map <- res_scores$representatives_map   # mapping of representatives to raw features

dim(clustered_df)
#> [1] 173  36
rep_map
#> $`225.035@2.53`
#> [1] "203.053@2.50" "225.035@2.53"
```

The `rt_height` parameter defines the maximum RT span for forming a
cluster: features whose RTs differ by less than this value are grouped.
Within each RT-based group, pairwise correlations between features are
calculated and partitioned at `corr_thresh`. The supplied `scores`
determine the representative feature for each subcluster (here, the
feature with the highest pre-normalisation mean intensity).

### How representatives are selected with the `"correlations"` method

With `method = "correlations"`, features are first grouped by
`rt_height`, and then summarised within each RT group according to
`corr_thresh` and `cut_height`:

- RT cluster of size 1: retained unchanged.
- RT cluster of size 2:
  - If `|corr| >= corr_thresh`, the pair is summarised as a synthetic
    PC1 feature (`SynthFeat@*`).
  - Otherwise, both features are retained.
- RT cluster of size ≥ 3: hierarchical clustering (`ClustOfVar`) is cut
  at `cut_height`, and each resulting multi-feature subcluster is
  summarised as a synthetic PC1 oriented to have positive correlation
  with its first feature.

In all cases, `representatives_map` maps each synthetic feature name to
the original features incorporated into it.

### Example 2: Correlation-based summarisation within RT clusters

``` r

res_corr <- cluster_features_by_retention_time(
  df = normalised_df,
  target_cols = "@",
  is_qc = grepl("^sQC", normalised_df$sample_type),
  rt_height = 0.07,
  method = "correlations",
  cut_height = 0.26,
  corr_thresh = 0.75
)

clustered_df_corr <- res_corr$clustered_df
rep_map_corr <- res_corr$representatives_map

dim(clustered_df_corr)
#> [1] 173  36
rep_map_corr
#> $`SynthFeat@1`
#> [1] "203.053@2.50" "225.035@2.53"
```

### Tips

- Set `rt_height` to reflect the instrument’s RT precision; smaller
  values produce tighter RT clusters.
- For `"scores"`, ensure that `scores` is a **named numeric vector**
  aligned with `target_cols`. Using pre-normalisation mean intensities
  across study samples is a simple, interpretable choice.
- For `"correlations"`, tune `cut_height` and `corr_thresh` to adjust
  the merging stringency for correlated features.
- Always inspect `representatives_map` to trace each representative back
  to its original features for reporting, audit trails, or sensitivity
  analyses.
