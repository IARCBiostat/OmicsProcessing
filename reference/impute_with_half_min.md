# Impute Missing Values with Half the Minimum

This function imputes missing values in numeric columns by replacing
each `NA` with half the minimum non-missing value of that column. You
can restrict imputation to a subset of columns using the `cols`
argument.

## Usage

``` r
impute_with_half_min(df, cols = NULL)
```

## Arguments

- df:

  A data frame containing numeric columns to impute.

- cols:

  Optional. A character vector of column names to impute. If `NULL`, all
  numeric columns are imputed.

## Value

A data frame with missing values imputed in specified (or all numeric)
columns.

## Details

Half-minimum imputation assumes **strictly positive** raw-scale
measurements with left-censored missingness (below the limit of
detection). When any selected numeric column contains negative values
(for example log-transformed intensities, z-scores, or Olink NPX
values), `0.5 * min` places imputed values *above* the observed minimum
(`0.5 * (-4) = -2`), so a warning is emitted advising median or
model-based imputation instead. Columns whose minimum is exactly `0` are
imputed with `0` and do not trigger the warning. Entirely missing
columns are left as `NA` with a warning rather than filled with `Inf`.

## Examples

``` r
if (FALSE) { # \dontrun{
impute_with_half_min(df) # Impute all numeric columns
impute_with_half_min(df, cols = c("a", "b")) # Impute only columns a and b
} # }
```
