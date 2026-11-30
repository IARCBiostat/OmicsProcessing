# PCA-Based Outlier Detection Using LOF

Performs Principal Component Analysis (PCA) on a data frame and
identifies sample outliers using the Local Outlier Factor (LOF) method.
Optionally returns a pair plot of up to the first 10 principal
components and a standalone PC1 vs PC2 scatter plot, both coloured by
LOF with outliers flagged by point shape (triangles). Samples detected
as outliers are removed from the returned data.

## Usage

``` r
outlier_pca_lof(df, return_ggplot = TRUE, verbose = TRUE)
```

## Arguments

- df:

  A data frame with samples in rows and features in columns. Must not
  contain missing values.

- return_ggplot:

  Logical; if `TRUE`, returns the PCA pair plot and standalone PC1 vs
  PC2 scatter plot highlighting outliers.

- verbose:

  Logical; if `TRUE`, prints progress messages.

## Value

A list with the following elements:

- df:

  Filtered data frame with outliers removed. If missing values are
  present, the original input is returned unchanged.

- plot_samples_outlier:

  A
  [`GGally::ggpairs`](https://ggobi.github.io/ggally/reference/ggpairs.html)
  plot object showing PCA pairs coloured by LOF with outliers flagged as
  triangles, or `NULL` if `return_ggplot = FALSE`, fewer than 2 PCs are
  available, or missing values were found.

- plot_samples_outlier_pc1_pc2:

  A `ggplot2` scatter plot of PC1 vs PC2 coloured by LOF with outliers
  flagged as triangles and labelled by sample ID, or `NULL` if
  `return_ggplot = FALSE`, fewer than 2 PCs are available, or missing
  values were found.

- id_samples_outlier:

  A character vector of sample IDs (rownames) identified as outliers, or
  `NULL` if skipped.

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
