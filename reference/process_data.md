# Process feature data

This function processes feature data given specified metadata. It
supports exclusion of features with extreme missingness, various
imputation methods, transformation, plate correction, centering, and
case-control data handling.

## Usage

``` r
process_data(
  data,
  data_meta_features = NULL,
  data_meta_samples = NULL,
  col_samples,
  col_features = NULL,
  save = FALSE,
  path_out = NULL,
  path_outliers = NULL,
  exclusion_extreme_feature = FALSE,
  missing_pct_feature = NULL,
  exclusion_extreme_sample = FALSE,
  missing_pct_sample = NULL,
  imputation = FALSE,
  imputation_method = NULL,
  col_LOD = NULL,
  knn_k = 10L,
  lcmd_log_transform = c("auto", "always", "never"),
  rf_n_cores = 1L,
  transformation = FALSE,
  transformation_method = NULL,
  outlier = FALSE,
  scale_pca = TRUE,
  outlier_before_transformation = FALSE,
  plate_correction = FALSE,
  cols_listRandom = NULL,
  cols_listFixedToKeep = NULL,
  cols_listFixedToRemove = NULL,
  col_HeteroSked = NULL,
  centre_scale = FALSE,
  case_control = FALSE,
  col_case_control = NULL,
  col_case_status = NULL
)
```

## Arguments

- data:

  A data frame with the first column as sample IDs and remaining columns
  containing feature values, where feature IDs are the column names.

- data_meta_features:

  Optional data frame containing metadata for the features, including
  information such as limit of detection and missingness percentage.
  Required for `imputation_method = "LOD"`; optional for
  `plate_correction = TRUE` (auto-built from feature column names in
  `data` when omitted).

- data_meta_samples:

  A data frame containing metadata for the samples, including
  information necessary for plate correction and case-control analysis.

- col_samples:

  A string specifying the column name in `data` that contains sample IDs
  (e.g., `"Idepic_Bio"`).

- col_features:

  A string specifying the column name in `data_meta_features` that
  contains feature IDs, which should match the column names of `data`
  (e.g., `"UNIPROT"`).

- save:

  A logical for whether you want to save the feature data, plots, and
  exclusion info. Default is `FALSE`.

- path_out:

  A string specifying the output directory where the processed data will
  be saved (created if it does not exist).

- path_outliers:

  A string specifying the output directory where outlier plots and
  exclusion info will be saved (defaults to `path_out` when `NULL`).

- exclusion_extreme_feature:

  A logical flag indicating whether to exclude features with extreme
  missingness. Default is `FALSE`.

- missing_pct_feature:

  A numeric value specifying the threshold percentage for missingness
  above which features will be excluded (e.g., `0.9`).

- exclusion_extreme_sample:

  A logical flag indicating whether to exclude samples with extreme
  missingness. Default is `FALSE`.

- missing_pct_sample:

  A numeric value specifying the threshold percentage for missingness
  above which samples will be excluded (e.g., `0.9`).

- imputation:

  A logical flag indicating whether imputation should be performed.
  Default is `FALSE`.

- imputation_method:

  A string specifying the method to use for imputation. Options include
  `"LOD"`, `"1/5th"`, `"KNN"`, `"PPCA"`, `"median"`, `"mean"`, `"RF"`,
  and `"LCMD"`.

- col_LOD:

  A string specifying the column name in `data_meta_features` that
  contains the limit of detection (LOD) values, required if
  `imputation_method` is `"LOD"`.

- knn_k:

  Positive integer number of nearest neighboring features forwarded to
  [`impute_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_data.md)
  when `imputation_method = "KNN"`. Default is `10L`.

- lcmd_log_transform:

  Character string (`"auto"`, `"always"`, or `"never"`) forwarded to
  [`impute_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_data.md)
  when `imputation_method = "LCMD"`. Default is `"auto"`.

- rf_n_cores:

  Positive integer number of CPU cores forwarded to
  [`impute_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/impute_data.md)
  when `imputation_method = "RF"`. Default is `1L` (sequential
  execution).

- transformation:

  A logical flag indicating whether transformation should be performed.
  Default is `FALSE`.

- transformation_method:

  A string specifying the method to use for transformation. Options
  include `"InvRank"`, `"Log10"`, `"Log10Capped"`, and
  `"Log10ExclExtremes"`. The log-based methods are skipped, with a
  warning, if any value is zero or negative; the data then continues
  through the pipeline untransformed.

- outlier:

  A logical flag indicating whether outlier exclusion should be
  performed across features and samples. Default is `FALSE`. Detection
  is done by
  [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md),
  which from version 1.4.0 scales features to unit variance before PCA.
  The excluded samples can therefore differ from those excluded by
  version 1.3.1 or earlier; see the "Behaviour change" section of
  [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md).

- scale_pca:

  Logical; forwarded to
  [`outlier_pca_lof()`](https://iarcbiostat.github.io/OmicsProcessing/reference/outlier_pca_lof.md)
  when `outlier = TRUE`. Defaults to `TRUE` so features are scaled to
  unit variance before PCA. Set to `FALSE` for unscaled covariance PCA.

- outlier_before_transformation:

  Logical; if `TRUE` and both `outlier = TRUE` and
  `transformation = TRUE`, PCA + LOF outlier exclusion runs *before*
  [`transform_data()`](https://iarcbiostat.github.io/OmicsProcessing/reference/transform_data.md)
  so rank-based transformations such as `"InvRank"` do not compress
  extreme spikes before detection. Default is `FALSE` (runs after
  transformation).

- plate_correction:

  Logical; if `TRUE`, performs linear mixed-model plate/batch correction
  via
  [`normalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/normalization_residualMixedModels.md).
  For each feature `Y`, fits
  `Y ~ fixed_to_keep + fixed_to_remove + (1 | random)` using
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) (or
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) with `varIdent`
  weights when `col_HeteroSked` is supplied), and reconstructs the
  normalised values as the fitted contribution of `cols_listFixedToKeep`
  plus the model residuals – removing random effects and unwanted fixed
  effects while retaining biological signal. Requires
  `data_meta_samples` containing all referenced covariates; when
  `data_meta_features` and `col_features` are supplied, only the feature
  ID column is used to match feature columns in `data` (other feature
  metadata columns are not used by the mixed model). Default is `FALSE`.

- cols_listRandom:

  Character string or vector specifying column(s) in `data_meta_samples`
  modelled as random intercepts and **removed** (e.g., technical
  grouping variables such as `"plate"`, `"batch"`, or `"batch_plate"`).

- cols_listFixedToKeep:

  Character vector specifying column(s) in `data_meta_samples` modelled
  as fixed effects whose effects are **retained** in the normalised
  output (e.g., biological or study-design covariates such as
  `c("age", "center")` or `c("Center", "Country")`).

- cols_listFixedToRemove:

  Optional character vector specifying column(s) in `data_meta_samples`
  modelled as fixed effects and **removed** (e.g., nuisance covariates
  such as `"sex"` or `"fasting_status"`). Default is `NULL`.

- col_HeteroSked:

  Optional character scalar specifying a grouping column in
  `data_meta_samples` (which must also be included in `cols_listRandom`)
  for which group-specific residual variances are modelled via
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html). Default is
  `NULL`.

- centre_scale:

  A logical flag indicating whether to center and scale the data.
  Default is `FALSE`.

- case_control:

  A logical flag indicating whether the data are case-control and if
  matched samples should be handled accordingly. Default is `FALSE`.

- col_case_control:

  A string specifying the column name in `data_meta_samples` that
  contains matched case-control set IDs (e.g., `"Match_Caseset"`).

- col_case_status:

  Optional string specifying the column name in `data_meta_samples`
  containing case/control status (e.g., `"case_status"` or
  `"case_ctrl"`). When provided, a matched set is retained only if it
  contains at least one case and at least one control (supporting 1:1,
  1:2, and 1:M matching while dropping degenerate 0-case or 0-control
  sets). Default is `NULL`.

## Value

A list containing the processed feature data (`df_features`), filtered
sample and feature metadata (`df_meta_samples`, `df_meta_features`), and
excluded IDs (`id_exclusions`). When `outlier = TRUE`, the list also
includes the PCA + LOF pair plot (`plot_samples_outlier`) and the
standalone PC1 vs PC2 scatter plot (`plot_samples_outlier_pc1_pc2`).
When `save = TRUE`, outputs are additionally saved to `path_out` and
`path_outliers`.

## Details

This function performs several data processing steps (in order):

- Excludes features with extreme missingness based on a specified
  threshold.

- Excludes samples with extreme missingness based on a specified
  threshold.

- Imputes missing values using various methods.

- Transforms the data using specified methods.

- Excludes outlying samples using PCA and LOF.

- Handles case-control data to ensure matched samples are treated
  appropriately.

- Corrects for plate effects using specified random and fixed effects.

- Centers and scales the data if `centre_scale` is `TRUE`.
