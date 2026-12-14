# Normalize Feature Data Using Residual Mixed Models

Normalises omics feature data by fitting a per-feature linear mixed
model (`Y ~ listFixedToKeep + listFixedToRemove + (1 | listRandom)`) via
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) (or
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) with `varIdent`
variance weights when `HeteroSked` is supplied), and reconstructing each
feature as the fitted contribution of `listFixedToKeep` plus the model
residuals. This removes technical random effects (`listRandom`) and
unwanted fixed effects (`listFixedToRemove`) while preserving biological
covariates (`listFixedToKeep`). Residuals are computed with
[`FUNnormalization_residualMixedModels()`](https://iarcbiostat.github.io/OmicsProcessing/reference/FUNnormalization_residualMixedModels.md).
The method is detailed in <https://www.mdpi.com/2218-1989/11/9/631>.

## Usage

``` r
normalization_residualMixedModels(
  list,
  identifier = c("ID_sample"),
  listRandom = NULL,
  listFixedToKeep = NULL,
  listFixedToRemove = NULL,
  HeteroSked = NULL
)
```

## Arguments

- list:

  A named list containing three elements:

  data_features

  :   A data frame or tibble of dimensions n x (K+p) with:

      n

      :   Number of observations.

      p

      :   Number of features.

      K

      :   Number of variables used for unique identification of
          individuals.

  data_samples

  :   A data frame or tibble of dimensions n x (K+d) containing the
      sample identifier(s) and all covariates referenced in
      `listRandom`, `listFixedToKeep`, `listFixedToRemove`, and
      `HeteroSked`.

  data_meta_features

  :   A data frame containing at least a `Name` column listing the
      feature column names in `data_features` to be normalised (other
      metadata columns are not used by the mixed model).

- identifier:

  A character vector of column name(s) uniquely identifying samples in
  both `data_features` and `data_samples`.

- listRandom:

  Character vector of column name(s) in `data_samples` modelled as
  random intercepts and **removed** (e.g., `"plate"`, `"batch"`, or
  nested grouping variables).

- listFixedToKeep:

  Character vector of column name(s) in `data_samples` modelled as fixed
  effects whose contribution is **retained** in the normalised output
  (e.g., biological covariates such as `c("age", "center")`).

- listFixedToRemove:

  Optional character vector of column name(s) in `data_samples` modelled
  as fixed effects and **removed** (e.g., nuisance covariates such as
  `"sex"` or `"fasting_status"`).

- HeteroSked:

  Optional character scalar naming a grouping column in `data_samples`
  (must also be in `listRandom`) for which group-specific residual
  variances are modelled via
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html).

## Value

A tibble containing the sample identifier column(s) and the normalised
feature columns in the same row and column order as `list$data_features`
(restricted to features present in `list$data_meta_features$Name`).
