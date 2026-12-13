# Apply Data Transformation to Data Frame

This function applies various data transformations to a numeric data
frame based on a specified transformation method. Supported methods
include "InvRank", "Log10", "Log10Capped", and "Log10ExclExtremes".

## Usage

``` r
transform_data(df, transformation_method)
```

## Arguments

- df:

  A data frame containing numeric data for transformation.

- transformation_method:

  A string specifying the transformation method to apply. Supported
  values are "InvRank", "Log10", "Log10Capped", and "Log10ExclExtremes".

## Value

A list containing:

- df:

  The transformed data frame with the applied method.

- transformation_method:

  Character label of the applied transformation method, or `"FALSE"` if
  skipped.

- centre_scale:

  Character label (`"TRUE"` or `"FALSE"`) indicating whether the
  transformation centered and scaled the data.

If conditions are not met for the specified transformation method, the
original data frame will be returned in the list.

## Details

The log-based methods (`"Log10"`, `"Log10Capped"` and
`"Log10ExclExtremes"`) need strictly positive data. If any value is zero
or negative, the transformation is skipped for the whole data frame: the
data is returned unchanged and a warning names the affected features.
