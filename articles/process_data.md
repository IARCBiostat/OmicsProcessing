# Semi-automated pipeline with process_data()

## The `process_data()` documentation

This package provides a general function
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
for the pre-analysis processing of omics data (e.g.,
proteomics/metabolomics). All processing steps are optional and can be
tailored to your specific requirements. This function performs the
following processing steps (in order):

1.  Excludes features with extreme missingness based on a specified
    threshold
2.  Excludes samples with extreme missingness based on a specified
    threshold
3.  Imputes missing values using various methods
4.  Transforms the data using specified methods
5.  Excludes outlying samples using PCA and LOF
6.  Handles matched case-control data to ensure matched samples are
    treated appropriately
7.  Corrects for plate/batch effects using specified random and fixed
    effects
8.  Centers and scales the data

[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
expects up to three input data frames:

1.  **Feature data** (`data`): column 1 = sample IDs; remaining columns
    = numeric feature values.
2.  **Feature metadata** (`data_meta_features`): contains a feature ID
    column matching the feature column names in `data`, plus
    feature-level information (e.g., `%` missing, `LOD`). Required for
    `LOD` imputation; optional for plate correction (auto-built from the
    feature columns of `data` when omitted).
3.  **Sample metadata** (`data_meta_samples`): contains the sample ID
    column matching `data`, plus sample-level covariates (e.g., `plate`,
    `batch`, `age`, `sex`, `center`, or case-control matching IDs).
    Required for plate correction and matched case-control handling.

It returns a list containing:

1.  `df_features`: processed feature data frame
2.  `df_meta_samples`: filtered sample metadata
3.  `df_meta_features`: filtered feature metadata
4.  `plot_samples_outlier`: PCA + LOF pair plot (up to the first 10 PCs)
    with outliers flagged by shape as triangles (when `outlier = TRUE`)
5.  `plot_samples_outlier_pc1_pc2`: standalone PC1 vs PC2 scatter plot
    with outliers flagged as triangles and labelled by sample ID (when
    `outlier = TRUE`)
6.  `id_exclusions`: a list of excluded IDs:
    - `id_features_exclude`: feature IDs excluded for extreme feature
      missingness
    - `id_samples_exclude`: sample IDs excluded for extreme sample
      missingness
    - `id_samples_outlier`: sample IDs excluded in PCA/LOF analysis
    - `id_samples_casecontrol`: sample IDs excluded because a matched
      case-control partner was excluded

## Preparing the example data

`OmicsProcessing` ships with two synthetic flat example datasets:
`example_proteomics` (an Olink-style case-cohort study with 210 samples
and 40 UniProt proteins on NPX scale) and `example_metabolomics` (an
untargeted LC-MS 1:1 matched case-control study).

For most of this vignette we use `example_proteomics` (case-cohort
design, so `case_control = FALSE`), formatted into the three tables
required by
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md):

``` r

library(OmicsProcessing)

data("example_proteomics")

meta_cols <- c("sample_id", "subcohort", "case_status", "batch", "plate", "center", "sex", "age")
protein_cols <- setdiff(names(example_proteomics), meta_cols)

data_features <- example_proteomics[, c("sample_id", protein_cols)]
data_meta_samples <- example_proteomics[, meta_cols]
data_meta_features <- data.frame(
  UNIPROT = protein_cols,
  missing_pct = colMeans(is.na(example_proteomics[, protein_cols])),
  LOD = apply(example_proteomics[, protein_cols], 2, min, na.rm = TRUE) / 2,
  row.names = NULL
)

dim(data_features)
#> [1] 210  41
head(data_meta_samples[, 1:6])
#>   sample_id subcohort case_status  batch  plate center
#> 1  PROT_001      TRUE           0 Batch1 Plate1     C3
#> 2  PROT_002      TRUE           0 Batch1 Plate1     C3
#> 3  PROT_003     FALSE           1 Batch1 Plate1     C1
#> 4  PROT_004      TRUE           0 Batch1 Plate1     C1
#> 5  PROT_005     FALSE           1 Batch1 Plate1     C1
#> 6  PROT_006      TRUE           1 Batch1 Plate1     C2
head(data_meta_features)
#>   UNIPROT missing_pct      LOD
#> 1  P01375 0.014285714 2.663161
#> 2  P05231 0.019047619 1.957166
#> 3  P10145 0.014285714 1.701113
#> 4  P01584 0.004761905 2.158405
#> 5  P13500 0.014285714 1.044668
#> 6  P02741 0.061904762 2.623322
```

## How to use `process_data()`

All arguments are independent and examples are given below. Each
underlying function (e.g.,
[`impute_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_data.md))
can also be used independently of
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md).

### Sample and feature exclusions for \>10% missingness

``` r

data_processed <- process_data(
  data = data_features,
  col_samples = "sample_id",
  exclusion_extreme_feature = TRUE,
  missing_pct_feature = 0.1,
  exclusion_extreme_sample = TRUE,
  missing_pct_sample = 0.1
)
#> # Exclusion features: excluding features with more than 10% missingness 
#> ## Exclusion features: excluded 10 feature(s) 
#> # Exclusion samples: excluding samples with more than 10% missingness 
#> ## Exclusion samples: excluded 24 sample(s) 
#> ### total feature(s) excluded = 10 
#> ### total sample(s) excluded = 24 
#> # returning a list of data and exclusion IDs
```

### Imputation of missing feature data

``` r

data_processed <- process_data(
  data = data_features,
  col_samples = "sample_id",
  imputation = TRUE,
  imputation_method = "mean"
)
#> ## Imputation using mean 
#> ### total feature(s) excluded = 0 
#> ### total sample(s) excluded = 0 
#> # returning a list of data and exclusion IDs
```

If imputing using limit of detection (`"LOD"`), you must provide a
feature metadata table containing the feature ID column and the `LOD`
column:

``` r

data_processed <- process_data(
  data = data_features,
  data_meta_features = data_meta_features,
  col_features = "UNIPROT",
  col_LOD = "LOD",
  col_samples = "sample_id",
  imputation = TRUE,
  imputation_method = "LOD"
)
#> ## Imputation using LOD 
#> ### total feature(s) excluded = 0 
#> ### total sample(s) excluded = 0 
#> # returning a list of data and exclusion IDs
```

### Transformation of feature data

Transformation by all `Log10` methods (`"Log10"`, `"Log10Capped"`,
`"Log10ExclExtremes"`) will also perform centering and scaling to a mean
of 0. For Olink NPX data (already on a log2 scale), rank-based inverse
normal transformation (`"InvRank"`) is typically preferred:

``` r

data_processed <- process_data(
  data = data_features,
  col_samples = "sample_id",
  transformation = TRUE,
  transformation_method = "InvRank"
)
#> ## Transformation using InvRank 
#> ### total feature(s) excluded = 0 
#> ### total sample(s) excluded = 0 
#> # returning a list of data and exclusion IDs
```

### Sample outlier exclusions based on PCA and LOF

Outlier detection runs on complete data, so combine it with missingness
filtering and imputation. Internally this calls
[`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
with `scale_pca = TRUE` by default so features are scaled to unit
variance before PCA (pass `scale_pca = FALSE` only if unscaled
covariance PCA is desired; see the [Outlier
removal](https://iarcbiostat.github.io/OmicsProcessing/articles/outlier-removal.md)
vignette for details on the PCA + LOF + Tukey methodology, or if you
need QC-aware or stratified outlier detection). If you combine
`outlier = TRUE` with rank-based inverse normal transformation
(`transformation_method = "InvRank"`), you can also set
`outlier_before_transformation = TRUE` so extreme spikes are detected
before rank transformation compresses them. Similarly, imputation tuning
arguments (`knn_k`, `lcmd_log_transform`, `rf_n_cores`) are forwarded
directly to
[`impute_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_data.md).
`example_proteomics` contains three injected outlier samples
(`PROT_018`, `PROT_095`, `PROT_172`), which are flagged and removed
automatically:

> **Behaviour change in version 1.4.0.**
> [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
> now scales features to unit variance before PCA. Versions up to 1.3.1
> used unscaled PCA, so `process_data(outlier = TRUE)` can exclude a
> different set of samples after upgrading. To reproduce earlier
> results, pass `scale_pca = FALSE` to
> [`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md).

``` r

data_processed <- process_data(
  data = data_features,
  col_samples = "sample_id",
  exclusion_extreme_feature = TRUE,
  missing_pct_feature = 0.1,
  exclusion_extreme_sample = TRUE,
  missing_pct_sample = 0.1,
  imputation = TRUE,
  imputation_method = "mean",
  outlier = TRUE
)
#> # Exclusion features: excluding features with more than 10% missingness 
#> ## Exclusion features: excluded 10 feature(s) 
#> # Exclusion samples: excluding samples with more than 10% missingness 
#> ## Exclusion samples: excluded 24 sample(s) 
#> ## Imputation using mean 
#> # Outlier exclusion using PCA and LOF 
#> ## Excluded 3 sample(s)
#> ## Creating sample outlier plots
#> ### total feature(s) excluded = 10 
#> ### total sample(s) excluded = 27 
#> # returning a list of data, outlier plots, and exclusion IDs

data_processed$id_exclusions$id_samples_outlier
#> [1] "PROT_018" "PROT_095" "PROT_172"
```

When `outlier = TRUE`,
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
returns two diagnostic plots coloured by each sample’s Local Outlier
Factor (LOF) with detected outliers flagged as triangles:

- `data_processed$plot_samples_outlier`: a PCA pair plot (up to the
  first 10 PCs).
- `data_processed$plot_samples_outlier_pc1_pc2`: a standalone PC1 vs PC2
  scatter plot with percentage variance explained on the axes and
  detected outlier sample IDs labelled directly on the plot.

``` r

data_processed$plot_samples_outlier_pc1_pc2
```

![](process_data_files/figure-html/outlier-plot-pc1-pc2-1.png)

``` r

data_processed$plot_samples_outlier
```

![](process_data_files/figure-html/outlier-plot-1.png)

### Plate correction

Plate and batch correction removes unwanted technical variation while
preserving biological signal using per-feature linear mixed models via
[`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
(Viallon et al., 2021).

**What the model does:** For each feature $`Y`$, the function fits

``` math
Y \sim \text{fixed\_to\_keep} + \text{fixed\_to\_remove} + (1 \mid \text{random})
```

using [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) (or
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) with `varIdent`
variance weights when `col_HeteroSked` is supplied to allow different
residual variances across a grouping variable). Each normalised feature
is then reconstructed as the fitted contribution of
`cols_listFixedToKeep` plus the model residuals – removing the estimated
random effects and `cols_listFixedToRemove` fixed effects while
retaining biological variation.

**Which variables go into each argument:**

- `cols_listRandom`: technical grouping variables modelled as random
  intercepts and **removed** (e.g., `"plate"`, `"batch"`, or nested
  `c("batch", "plate")`).
- `cols_listFixedToKeep`: biological or study-design covariates modelled
  as fixed effects whose signal is **retained** in the normalised output
  (e.g., `c("age", "center")`, `"bmi"`, `"country"`).
- `cols_listFixedToRemove`: nuisance variables modelled as fixed effects
  and **removed** (e.g., `"sex"`, `"fasting_status"`, or a low-level
  technical covariate).
- `col_HeteroSked` *(optional)*: a grouping column (must also appear in
  `cols_listRandom`) across which residual variance is allowed to differ
  via [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html).

> **Row order (behaviour change in version 1.4.0).** Plate correction
> now returns samples in the same order as the input `data`. Versions up
> to 1.3.1 returned them sorted by sample ID. The values are unchanged,
> so match results from different versions by sample ID, not by row
> position. To get the earlier order, sort the output by the sample ID
> column. The same applies when calling
> [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
> directly.

Note that inside the mixed model, `data_meta_features` is used solely to
match feature IDs against the column names of `data` (its other metadata
columns such as `LOD` or `missing_pct` are not used by the mixed model).
If your study also records injection run order, you can visually inspect
before/after feature profiles with
[`plot_omics_distributions()`](https://iarcbiostat.github.io/OmicsProcessing/articles/plot-omics-distributions.md):

``` r

data_processed <- process_data(
  data = data_features,
  data_meta_samples = data_meta_samples,
  col_samples = "sample_id",
  data_meta_features = data_meta_features,
  col_features = "UNIPROT",
  col_LOD = "LOD",
  exclusion_extreme_feature = TRUE,
  missing_pct_feature = 0.5,
  exclusion_extreme_sample = TRUE,
  missing_pct_sample = 0.5,
  imputation = TRUE,
  imputation_method = "LOD",
  transformation = TRUE,
  transformation_method = "InvRank",
  outlier = TRUE,
  plate_correction = TRUE,
  cols_listRandom = c("plate"),
  cols_listFixedToKeep = c("age", "center"),
  cols_listFixedToRemove = c("sex"),
  col_HeteroSked = NULL
)
```

``` r

dim(data_processed$df_features)
#> [1] 203  37
data_processed$id_exclusions
#> $id_features_exclude
#> [1] "P04275" "P02749" "P00747" "P01024"
#> 
#> $id_samples_exclude
#> [1] "PROT_012" "PROT_055" "PROT_110" "PROT_152" "PROT_195"
#> 
#> $id_samples_outlier
#> [1] "PROT_018" "PROT_095"
#> 
#> $id_samples_casecontrol
#> NULL
```

#### Plate correction without feature metadata

When running plate correction without `"LOD"` imputation, supplying
`data_meta_features` (and `col_features`) is optional — if omitted,
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)
automatically builds the feature list from the columns of `data`
(provide `data_meta_features` and `col_features` only if you want to
restrict which features are normalised or also run `"LOD"` imputation):

``` r

plate_only <- process_data(
  data = data_features,
  data_meta_samples = data_meta_samples,
  col_samples = "sample_id",
  plate_correction = TRUE,
  cols_listRandom = c("plate"),
  cols_listFixedToKeep = c("age", "center"),
  cols_listFixedToRemove = c("sex"),
  col_HeteroSked = NULL
)
```

``` r

dim(plate_only$df_features)
#> [1] 210  41
```

### Matched case-control handling

In a case-cohort study like `example_proteomics`, excluding a sample
does not affect other participants (`case_control = FALSE`). By
contrast, in a 1:1 matched case-control study, excluding a sample due to
missingness or outlier status requires also excluding its matched
partner.

We can demonstrate this using `example_metabolomics`, which contains 90
matched case-control pairs (alongside 36 pooled QC rows that we remove
before passing study samples into
[`process_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/process_data.md)):

``` r

data("example_metabolomics")

metab_study <- dplyr::filter(example_metabolomics, !is_qc)
metab_features_cols <- resolve_target_cols(metab_study, "@")

metab_features <- metab_study[, c("sample_id", metab_features_cols)]
metab_meta_samples <- metab_study[, c(
  "sample_id", "batch", "plate", "case_status",
  "case_control_match", "center", "sex", "age"
)]
metab_meta_features <- data.frame(
  ID_feature = metab_features_cols,
  missing_pct = colMeans(is.na(metab_study[, metab_features_cols])),
  LOD = apply(metab_study[, metab_features_cols], 2, min, na.rm = TRUE) / 2,
  row.names = NULL
)

metab_processed <- process_data(
  data = metab_features,
  data_meta_features = metab_meta_features,
  data_meta_samples = metab_meta_samples,
  col_samples = "sample_id",
  col_features = "ID_feature",
  exclusion_extreme_feature = TRUE,
  missing_pct_feature = 0.5,
  exclusion_extreme_sample = TRUE,
  missing_pct_sample = 0.5,
  imputation = TRUE,
  imputation_method = "mean",
  transformation = TRUE,
  transformation_method = "InvRank",
  outlier = TRUE,
  case_control = TRUE,
  col_case_control = "case_control_match",
  col_case_status = "case_status"
)
#> # Exclusion features: excluding features with more than 50% missingness 
#> ## Exclusion features: excluded 4 feature(s) 
#> # Exclusion samples: excluding samples with more than 50% missingness 
#> ## Exclusion samples: excluded 5 sample(s) 
#> ## Imputation using mean 
#> ## Transformation using InvRank 
#> # Outlier exclusion using PCA and LOF 
#> ## Excluded 3 sample(s)
#> ## Creating sample outlier plots
#> # Filter for case control status 
#> ## Excluded 6 samples due to already excluded or invalid matched caseset 
#> ### total feature(s) excluded = 4 
#> ### total sample(s) excluded = 14 
#> # returning a list of data, outlier plots, and exclusion IDs

metab_processed$id_exclusions
#> $id_features_exclude
#> [1] "412.188@11.30" "455.221@12.05" "498.254@12.80" "521.301@13.55"
#> 
#> $id_samples_exclude
#> [1] "Sample_010" "Sample_046" "Sample_081" "Sample_122" "Sample_158"
#> 
#> $id_samples_outlier
#> [1] "Sample_022" "Sample_085" "Sample_148"
#> 
#> $id_samples_casecontrol
#> [1] "Sample_009" "Sample_049" "Sample_051" "Sample_055" "Sample_092"
#> [6] "Sample_115"
```

### Other options

Centering and scaling can be performed using `centre_scale = TRUE`.
Centering and scaling is performed for log-based transformations at the
point of the transformation, regardless of whether
`centre_scale = TRUE`.

The processed data, the IDs for excluded samples and features, and the
outlier plots can be saved to disk by setting `save = TRUE` and
providing output directories via `path_out = "path/to/directory/"` and
`path_outliers = "path/to/directory/exclusions/"`.

## References

1.  Application of linear mixed models to remove unwanted variability
    (e.g., batch) and preserve biological variations while accounting
    for potential differences in the residual variances across studies
    (Viallon et al., 2021). The functions implementing this
    ([`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md)
    and
    [`FUNnormalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/FUNnormalization_residualMixedModels.md))
    utilise the R packages
    [`{pcpr2}`](https://github.com/JoeRothwell/pcpr2),
    [`{lme4}`](https://github.com/lme4/lme4), and
    [`{nlme}`](https://cran.r-project.org/web/packages/nlme/index.html)
    - Viallon V, His M, Rinaldi S, et al. A New Pipeline for the
      Normalization and Pooling of Metabolomics Data. Metabolites.
      2021;11(9):631. Published 2021 Sep 17.
      [doi:10.3390/metabo11090631](https://pmc.ncbi.nlm.nih.gov/articles/PMC8467830/).
    - `{PCPR2}`: Fages & Ferrari et al. (2014) Investigating sources of
      variability in metabolomic data in the EPIC study: the Principal
      Component Partial R-square (PC-PR2) method. Metabolomics 10(6):
      1074-1083, [doi:
      10.1007/s11306-014-0647-9](https://link.springer.com/article/10.1007/s11306-014-0647-9)
    - [lme4](https://github.com/lme4/lme4/): Bates, D., Mächler, M.,
      Bolker, B., & Walker, S. (2015). Fitting Linear Mixed-Effects
      Models Using lme4. Journal of Statistical Software, 67(1), 1–48.
      [doi.org/10.18637/jss.v067.i01](https://www.jstatsoft.org/article/view/v067i01).
    - [nlme](https://svn.r-project.org/R-packages/trunk/nlme/):
      Pinheiro, J. C. & Bates, D. M. Mixed-Effects Models in S and
      S-PLUS. (Springer, New York, 2000).
      [doi:10.1007/b98882](https://link.springer.com/book/10.1007/b98882)
2.  Sample exclusion performed using principal component analyses and a
    local outlier factor (Breunig et al., 2000) using a Tukey rule
    (Tukey, 1977) modified to account for skewness and multiple testing
    (Hubert and Vandervieren, 2008)
    - Markus M. Breunig, Hans-Peter Kriegel, Raymond T. Ng, and Jörg
      Sander. 2000. LOF: identifying density-based local outliers.
      SIGMOD Rec. 29, 2 (June 2000), 93–104.
      [doi.org/10.1145/335191.335388](https://dl.acm.org/doi/10.1145/335191.335388)
    - Tukey, J. W. Exploratory Data Analysis. (Addison-Wesley Publishing
      Company, 1977).
    - Hubert, M. and Vandervieren, E., (2008), An adjusted boxplot for
      skewed distributions, Computational Statistics & Data Analysis,
      52, issue 12, p. 5186-5201,
      [EconPapers.repec.org/RePEc:eee:csdana:v:52:y:2008:i:12:p:5186-5201](https://EconPapers.repec.org/RePEc:eee:csdana:v:52:y:2008:i:12:p:5186-5201).
3.  The implementation of sample exclusions is from the R package
    [`{bigutilsr}`](https://github.com/privefl/bigutilsr) and is
    described in detail by Florian Privé in [this blog
    post](https://privefl.github.io/blog/detecting-outlier-samples-in-pca/)
