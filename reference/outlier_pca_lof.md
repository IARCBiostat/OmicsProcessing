# PCA-Based Outlier Detection Using LOF

Performs Principal Component Analysis (PCA) on a data frame and
identifies sample outliers using the Local Outlier Factor (LOF) method.
Optionally returns a pair plot of up to the first 10 principal
components and a standalone PC1 vs PC2 scatter plot, both coloured by
LOF with outliers flagged by point shape (triangles). Samples detected
as outliers are removed from the returned data.

## Usage

``` r
outlier_pca_lof(df, return_ggplot = TRUE, verbose = TRUE, scale_pca = TRUE)
```

## Arguments

- df:

  A numeric data frame with samples in rows and features in columns.
  Must not contain missing values. Other inputs, such as a matrix, are
  rejected with an error.

- return_ggplot:

  Logical; if `TRUE`, returns the PCA pair plot and standalone PC1 vs
  PC2 scatter plot highlighting outliers.

- verbose:

  Logical; if `TRUE`, prints progress messages.

- scale_pca:

  Logical; if `TRUE` (default), features are scaled to unit variance
  (`stats::prcomp(..., center = TRUE, scale. = TRUE)`) before PCA so
  high-intensity raw-scale features do not dominate the leading
  principal components. Any zero-variance (constant) columns are
  automatically dropped from PCA with a warning while being retained in
  the returned `df`. Set to `FALSE` only if features are already on a
  comparable variance scale and unscaled covariance PCA is explicitly
  desired.

## Value

A list with the following elements:

- df:

  Filtered data frame with outliers removed. If missing values are
  present or detection is skipped, the original input is returned
  unchanged.

- plot_samples_outlier:

  A
  [`GGally::ggpairs`](https://ggobi.github.io/ggally/reference/ggpairs.html)
  plot object showing PCA pairs coloured by LOF with outliers flagged as
  triangles, or `NULL` if `return_ggplot = FALSE`, fewer than 2 PCs are
  available, or detection was skipped.

- plot_samples_outlier_pc1_pc2:

  A `ggplot2` scatter plot of PC1 vs PC2 coloured by LOF with outliers
  flagged as triangles and labelled by sample ID, or `NULL` if
  `return_ggplot = FALSE`, fewer than 2 PCs are available, or detection
  was skipped.

- id_samples_outlier:

  A character vector of sample IDs (rownames) identified as outliers, or
  `NULL` if skipped due to missing values.

## Details

[`bigutilsr::LOF()`](https://rdrr.io/pkg/bigutilsr/man/LOF.html)
evaluates local density using neighbourhood sizes `seq_k = c(4, 10, 30)`
by default. When fewer than 31 samples are provided
(`5 <= nrow(df) <= 30`), `seq_k` is restricted dynamically to values
strictly smaller than `nrow(df)` so LOF does not fail with a
nearest-neighbour error. Inputs with fewer than 5 samples (or with zero
non-constant features when `scale_pca = TRUE`) cannot be scored with LOF
and are returned unchanged with a warning.

## Behaviour change

From version 1.4.0, features are scaled to unit variance before PCA by
default (`scale_pca = TRUE`). Versions up to 1.3.1 ran PCA on centred
but unscaled data. The same input can therefore give a different set of
flagged outliers than it did under earlier versions. Set
`scale_pca = FALSE` to reproduce results from version 1.3.1 or earlier.

## Examples

``` r
if (FALSE) { # \dontrun{
result <- outlier_pca_lof(df = my_data)
head(result$df)
print(result$plot_samples_outlier)
print(result$plot_samples_outlier_pc1_pc2)
result$id_samples_outlier
} # }
```
