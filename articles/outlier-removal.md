# Outlier removal with remove_outliers()

## Preparing the example data

The modular workflow operates directly on the flat untargeted LC-MS
metabolomics dataset (`example_metabolomics`). Before detecting sample
outliers, we first run
[`filter_by_missingness()`](https://iarcbiostat.github.io/OmicsProcessing/reference/filter_by_missingness.md)
to remove features and non-QC samples with \>50% missingness:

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

dim(filtered_df)
#> [1] 211  37
```

## Outlier removal using PCA + LOF

``` r

outlier_results <- remove_outliers(
  filtered_df,
  target_cols = "@",
  is_qc = grepl("^sQC", filtered_df$sample_type),
  method = "pca-lof-overall",
  impute_method = "half-min-value",
  restore_missing_values = TRUE,
  return_ggplots = TRUE
)

clean_df <- outlier_results$df_filtered
outlier_results$excluded_ids
#> [1] "26"  "102"
dim(clean_df)
#> [1] 209  37
```

This function detects and removes outliers from the dataset using a
PCA + Local Outlier Factor (LOF) workflow. Outliers are identified only
among non-QC samples. Missing values can be imputed temporarily for
detection, and original `NA`s can be restored afterward. When
`return_ggplots = TRUE`, both `outlier_results$plot_samples_outlier`
(PCA pair plots) and `outlier_results$plot_samples_outlier_pc1_pc2`
(standalone PC1 vs PC2 scatter plots with labelled outlier sample IDs)
are returned as named lists (with entry `".all"` when no stratification
is used). In both plots, samples are coloured by LOF score and detected
outliers are flagged by shape as triangles. See
[`remove_outliers()`](https://iarcbiostat.github.io/OmicsProcessing/reference/remove_outliers.md).

> **Behaviour change in version 1.4.0.** Features are now scaled to unit
> variance before PCA by default (`scale_pca = TRUE`). Versions up to
> 1.3.1 ran PCA on centred but unscaled data, so the same dataset can
> give a different set of excluded samples after upgrading. To reproduce
> results from version 1.3.1 or earlier, pass `scale_pca = FALSE`.

``` r

outlier_results$plot_samples_outlier_pc1_pc2[[".all"]]
```

![](outlier-removal_files/figure-html/outlier-overall-plot-pc1-pc2-1.png)

``` r

outlier_results$plot_samples_outlier[[".all"]]
```

![](outlier-removal_files/figure-html/outlier-overall-plot-1.png)

### Optional: stratified outlier detection (`strata`)

By default, **no stratification** is used (all non-QC samples are
assessed together). When strong batch shifts are present before
normalisation, running detection globally can mask within-batch
outliers. You can optionally provide a **stratification variable** so
that outlier detection runs **independently within each stratum**, and
results are then merged:

- Supply `strata` as either:

  - the **name of a column** in `df`, or
  - an **external vector** of length `nrow(df)` (e.g., a custom
    grouping).

- Within each stratum:

  - QC rows are **excluded** from detection (but always kept in the
    final output).
  - If `impute_method = "half-min-value"`, imputation is performed
    **within that stratum** on `target_cols`.
  - PCA → LOF → Tukey thresholding are applied to identify outliers.

- The function returns the union of outlier sample IDs across strata and
  removes only those from the non-QC portion before recombining with QC
  rows.

- When `return_ggplots = TRUE`, you receive **named lists of per-stratum
  plots** in both `plot_samples_outlier` (PCA pair plots) and
  `plot_samples_outlier_pc1_pc2` (standalone PC1 vs PC2 scatter plots).

#### 1. Stratify by a column (`batch`)

Notice how stratifying by `"batch"` also detects the Batch 3 outlier
(row `177`) that was masked by batch offsets in the unstratified run:

``` r

res_batch <- remove_outliers(
  filtered_df,
  target_cols = "@",
  is_qc = grepl("^sQC", filtered_df$sample_type),
  strata = "batch",
  impute_method = "half-min-value",
  restore_missing_values = TRUE,
  return_ggplots = TRUE
)

res_batch$excluded_ids
#> [1] "89"  "102" "177" "214"
names(res_batch$plot_samples_outlier)
#> [1] "Batch1" "Batch2" "Batch3"
```

``` r

res_batch$plot_samples_outlier_pc1_pc2[["Batch1"]]
```

![](outlier-removal_files/figure-html/outlier-batch-plot-pc1-pc2-1.png)

``` r

res_batch$plot_samples_outlier[["Batch1"]]
```

![](outlier-removal_files/figure-html/outlier-batch-plot-1.png)

#### 2. Stratify by an external vector

You can also pass any external grouping vector of length `nrow(df)`.
Note that `target_cols` accepts `NULL`, a character vector of column
names, or a single regular expression string (resolved via
[`resolve_target_cols()`](https://iarcbiostat.github.io/OmicsProcessing/reference/resolve_target_cols.md)):

``` r

grp <- ifelse(filtered_df$center %in% c("C1", "C2"), "C12", "C3")

res_grp <- remove_outliers(
  filtered_df,
  target_cols = "@",
  is_qc = grepl("^sQC", filtered_df$sample_type),
  strata = grp,
  impute_method = "half-min-value",
  restore_missing_values = TRUE,
  return_ggplots = FALSE
)

res_grp$excluded_ids
#> [1] "27"  "30"  "102" "177" "26"
```

### Implementation notes & requirements

- **PCA:** implemented via
  `stats::prcomp(..., center = TRUE, scale. = scale_pca)`. By default,
  **`scale_pca = TRUE`** scales features to unit variance so that
  high-intensity raw-scale features do not dominate the leading
  principal components. Zero-variance (constant) columns are
  automatically dropped from PCA with a warning while being retained in
  `df_filtered`. Set `scale_pca = FALSE` only if your features are
  already on a common variance scale and unscaled covariance PCA is
  explicitly desired.
- **Why scale?** PCA follows variance, and on raw intensities a
  feature’s variance grows with its abundance. Without scaling, the
  leading components describe only the few most abundant features, so a
  sample that is abnormal in low-abundance features can go undetected.
  Scaling gives every feature equal weight. The trade-off is that noisy,
  low-variance features count as much as informative ones.
- **Temporary imputation (`impute_method`):** use `"half-min-value"`
  only for strictly positive raw intensities with left-censored
  (below-LOD) missingness. For log-transformed data, Olink NPX values,
  signed/negative features, or missing-at-random (MAR) technical
  failures, use **`impute_method = "median"`** instead so missing
  entries are placed at the centre of the distribution rather than
  distorting PCA.
- **LOF distances:** computed with
  [`bigutilsr::LOF()`](https://rdrr.io/pkg/bigutilsr/man/LOF.html).
- **Outlier thresholding:** via
  [`bigutilsr::tukey_mc_up()`](https://rdrr.io/pkg/bigutilsr/man/tukey_mc_up.html).

Practical constraints:

- You must have **enough non-QC samples per stratum** for PCA and LOF to
  be meaningful.
  [`bigutilsr::LOF()`](https://rdrr.io/pkg/bigutilsr/man/LOF.html) uses
  neighbour sizes `seq_k = c(4, 10, 30)` by default; for smaller strata
  (`5 <= n <= 30`),
  [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
  dynamically restricts `seq_k` to values strictly smaller than `n`, and
  strata with `n < 5` are skipped. Aim for **`n_samples_stratum > 30`**
  whenever possible for stable LOF estimates.
- Features in `target_cols` should be **numeric**, with **no infinite
  values**; missing values are handled by the optional imputation step
  and constant/zero-variance features are automatically excluded before
  scaled PCA with a warning.
- Very high **p/n ratios** (many more features than samples) can make
  PCA and LOF unstable. Consider filtering features before running this
  step.
- **ggplot generation requires at least 2 feature columns** in
  `target_cols` (up to 10 principal components are shown in the pair
  plot). If fewer than 2 are provided, plots cannot be generated and are
  returned as `NULL`.

**Returned values**

- `df_filtered`: input `df` with detected outlier **non-QC** rows
  removed (QC rows always retained).
- `plot_samples_outlier`: `NULL` or a **named list of PCA pair plots**
  (one per stratum) when `return_ggplots = TRUE` *and*
  `length(target_cols) >= 2`. Detected outliers are flagged as
  triangles.
- `plot_samples_outlier_pc1_pc2`: `NULL` or a **named list of standalone
  PC1 vs PC2 scatter plots** (one per stratum) when
  `return_ggplots = TRUE` *and* `length(target_cols) >= 2`, with
  detected outliers flagged as triangles and labelled by sample ID.
- `excluded_ids`: vector of removed row names (union across strata).

### How LOF works in PCA space (extra detail)

Outliers are identified using the Local Outlier Factor (LOF) algorithm
applied in PCA-reduced space. LOF detects locally sparse samples
relative to their neighbours, improving data consistency and reducing
technical noise.

**Extended description:** LOF is a density-based algorithm that compares
the local density of each point to that of its neighbours. It first
finds the *k* nearest neighbours (typically by Euclidean distance) and
computes each point’s **local reachability density (LRD)**—the inverse
of the average reachability distance that reflects local crowding.
Points in dense regions have high LRD; points in sparse regions have low
LRD. The **LOF score** is the ratio of the neighbours’ average LRD to
the point’s LRD; values near 1 indicate typical density, while values
well above 1 signal local sparsity and potential outliers.

When LOF runs in **PCA space** (e.g., first 10 principal components), it
assesses local density in a reduced subspace capturing the dominant
structure and variance. This projection trims noise and redundancy from
correlated features, improving robustness and efficiency. Samples with
high LOF scores are locally isolated relative to the main patterns in
the reduced space—indicating they may be biologically, technically, or
experimentally unusual rather than random fluctuations.
