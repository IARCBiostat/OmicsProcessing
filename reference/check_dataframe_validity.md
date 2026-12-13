# Validate a Numeric Data Frame for Omics Processing

Ensures the input is a data frame with at least 1 column, 2 rows, and
that all columns are numeric. Used across imputation and outlier
detection routines.

## Usage

``` r
check_dataframe_validity(df)
```

## Arguments

- df:

  An object to be validated.

## Value

TRUE if the input passes all checks; otherwise throws an error.
