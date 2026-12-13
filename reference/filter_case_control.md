# Filter Samples Based on Case-Control Matched-Set Validity

Filters samples in `df` and `df_meta_samples` to retain only valid
matched case-control sets among samples present in `df`. Rows with `NA`
in `col_case_control` are always excluded (never grouped into a matched
set).

## Usage

``` r
filter_case_control(
  df,
  df_meta_samples,
  col_case_control,
  col_samples,
  col_case_status = NULL
)
```

## Arguments

- df:

  A data frame containing feature data where rows represent samples and
  columns represent features.

- df_meta_samples:

  A data frame containing sample metadata with at least the columns
  specified by `col_case_control` and `col_samples`.

- col_case_control:

  A string specifying the column name in `df_meta_samples` that contains
  matched case-control set IDs.

- col_samples:

  A string specifying the column name in `df_meta_samples` containing
  sample IDs matching `rownames(df)`.

- col_case_status:

  Optional string specifying the column name in `df_meta_samples`
  containing case/control status (e.g., `1`/`0` or
  `"case"`/`"control"`). Default is `NULL`.

## Value

A list containing:

- df:

  The filtered feature data frame (preserving rownames and 1-column data
  frame structure).

- df_meta_samples:

  The filtered sample metadata data frame.

- id_samples_casecontrol:

  Character vector of sample IDs excluded due to invalid or incomplete
  matched sets.

## Details

When `col_case_status` is supplied (recommended), a matched set is
retained if and only if it contains at least two distinct non-`NA`
status values (i.e., at least one case and at least one control),
supporting 1:1, 1:2, and general 1:M matched designs while dropping
degenerate sets such as 0-case/2-control sets left behind after outlier
exclusion. When `col_case_status` is `NULL`, sets with fewer than 2
samples are dropped and sets of size `>= 2` are retained with a warning.
