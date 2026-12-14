# Calculate Intraclass Correlation Coefficient (ICC) in Parallel

Calculates the Intraclass Correlation Coefficient (ICC) for a set of
samples and quality controls using a linear mixed-effects model executed
across a registered foreach backend (or sequentially if none is
registered).

## Usage

``` r
calculate_ICC_parallel(
  df,
  id_samples,
  id_qc,
  log_transform = c("none", "log1p", "log2"),
  batch = NULL
)
```

## Arguments

- df:

  A data frame where rows = features and columns = samples. Column names
  should be sample IDs; row names should be feature IDs.

- id_samples:

  Column names or indices of the study sample columns in `df` (one
  column per subject). Must not include QC columns.

- id_qc:

  Column names or indices of the pooled quality control columns in `df`.
  Must not include sample columns. An error is raised if `id_samples`
  and `id_qc` share a column, list a column twice, or refer to a column
  that is not in `df`.

- log_transform:

  Character string specifying an optional transformation applied to
  feature intensities before fitting the mixed model: `"none"`
  (default), `"log1p"`, or `"log2"`. Recommended (`"log1p"` or `"log2"`)
  for right-skewed raw LC-MS peak areas so variance components are not
  dominated by extreme intensities. Features with values outside the
  transform domain (`<= -1` for `"log1p"`, `<= 0` for `"log2"`) return
  `NA`, with a warning.

- batch:

  Optional vector of batch (or plate) labels: one label per selected
  column, in the order `c(id_samples, id_qc)`. That is, the labels for
  the sample columns first, then the labels for the QC columns, each in
  the order the columns are listed in `id_samples` and `id_qc`. This is
  not necessarily the column order of `df`, and names on `batch` are not
  used to match labels to columns. See the section on supplying `batch`.
  When given, batch is added to the model as a fixed effect
  (`y ~ batch`), so a shift between batches is not counted as technical
  variance. A feature with fewer than two batches left after removing
  missing values is fitted without it.

## Value

A named numeric vector with one ICC value per row of `df`. A feature
whose ICC cannot be calculated is `NA`, and a single warning lists those
features by reason: values outside the log domain, fewer than 3 usable
values, model could not be fitted, or variance could not be estimated.

## Details

Note that, unlike most functions in OmicsProcessing, `df` is oriented
with **features in rows and samples in columns** (matching the reference
implementation).

From: <https://pmc.ncbi.nlm.nih.gov/articles/PMC6570933/> Based on:
<https://github.com/courtneyschiffman/Metabolomics-Filtering/blob/master/ICC.R>

## Supplying batch

The labels in `batch` must follow the order `c(id_samples, id_qc)`. The
safest way to build it is to look the labels up by column name:


    cols  <- c(id_samples, id_qc)
    batch <- meta$batch[match(cols, meta$sample_id)]

Do not pass a metadata column as it is unless the columns of `df` are
already arranged with all samples first and all QCs after them. When QC
columns sit between sample columns, as in run-order data, labels taken
in `df` column order are assigned to the wrong columns. No error is
raised and the resulting ICC values are too low.
