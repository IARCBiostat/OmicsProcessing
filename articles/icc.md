# Feature reliability with the ICC

The intraclass correlation coefficient (ICC) measures how much of a
feature’s variance is biological rather than technical.
[`calculate_ICC()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC.md)
estimates it per feature from two groups of columns:

- **study samples**: one column per subject. Differences between them
  give the biological variance.
- **pooled QC injections**: repeated measurements of the same material.
  Differences among them give the technical variance.

The ICC is the biological variance divided by the sum of the two. Values
near 1 mean the feature is measured reliably; values near 0 mean it is
mostly noise. The method follows Schiffman et al. (2019).

## Preparing the data

Unlike most functions in this package,
[`calculate_ICC()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC.md)
expects **features in rows and samples in columns**.
`example_metabolomics` has samples in rows, so we transpose it:

``` r

library(OmicsProcessing)

data("example_metabolomics")
meta <- example_metabolomics[, c("sample_id", "is_qc", "batch")]

feature_cols <- resolve_target_cols(example_metabolomics, "@")
df_icc <- as.data.frame(t(example_metabolomics[, feature_cols]))
colnames(df_icc) <- example_metabolomics$sample_id

dim(df_icc)
#> [1]  30 216
```

`id_samples` and `id_qc` name the two groups of columns. They must not
overlap:

``` r

id_samples <- meta$sample_id[!meta$is_qc]
id_qc <- meta$sample_id[meta$is_qc]

length(id_samples)
#> [1] 180
length(id_qc)
#> [1] 36
```

## Calculating the ICC

Raw LC-MS intensities are right-skewed, so we fit the model on the log
scale with `log_transform = "log2"`:

``` r

icc <- calculate_ICC(df_icc, id_samples, id_qc, log_transform = "log2")

round(summary(icc), 2)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    0.14    0.46    0.55    0.50    0.59    0.66
```

The result is a named vector with one value per feature. A feature
returns `NA` when its model cannot be fitted, when it has too few
values, or when it has values that cannot be log-transformed (zero or
negative with `"log2"`). In that case a single warning lists the
affected features by reason.

## Adjusting for batch

`example_metabolomics` was measured in three batches with a shift
between them. Without adjustment, that shift is counted as technical
variance and lowers the ICC. Passing `batch` adds it to the model as a
fixed effect.

**`batch` must hold one label per selected column, in the order
`c(id_samples, id_qc)`**: the labels for the samples first, then the
labels for the QCs. Build it by looking the labels up by column name:

``` r

cols <- c(id_samples, id_qc)
batch <- meta$batch[match(cols, meta$sample_id)]

icc_batch <- calculate_ICC(
  df_icc, id_samples, id_qc,
  log_transform = "log2",
  batch = batch
)

round(c(without_batch = median(icc), with_batch = median(icc_batch)), 2)
#> without_batch    with_batch 
#>          0.55          0.94
```

### A mistake to avoid

Do not pass the metadata column as it is. In this dataset the QC
injections sit between the samples, as they do in any run-order table:

``` r

head(meta$is_qc, 10)
#>  [1]  TRUE FALSE FALSE FALSE FALSE FALSE FALSE  TRUE FALSE FALSE
```

So the column order of `df_icc` is not “samples first, then QCs”, and
labels taken in column order are given to the wrong columns. There is no
error or warning; the ICC values are simply too low:

``` r

icc_misaligned <- calculate_ICC(
  df_icc, id_samples, id_qc,
  log_transform = "log2",
  batch = meta$batch # column order of df_icc: wrong
)

round(c(correct = median(icc_batch), misaligned = median(icc_misaligned)), 2)
#>    correct misaligned 
#>       0.94       0.47
```

Names on `batch` do not protect against this, because they are not used
to match labels to columns. Always build `batch` with
[`match()`](https://rdrr.io/r/base/match.html) as shown above.

## Using a subset of columns

`id_samples` and `id_qc` can select only some columns, for example the
first two batches. The same rule applies: `batch` has one label per
selected column, in the order `c(id_samples, id_qc)`.

``` r

keep <- meta$batch %in% c("Batch1", "Batch2")
id_samples_sub <- meta$sample_id[keep & !meta$is_qc]
id_qc_sub <- meta$sample_id[keep & meta$is_qc]

cols_sub <- c(id_samples_sub, id_qc_sub)
batch_sub <- meta$batch[match(cols_sub, meta$sample_id)]

icc_sub <- calculate_ICC(
  df_icc, id_samples_sub, id_qc_sub,
  log_transform = "log2",
  batch = batch_sub
)

round(summary(icc_sub), 2)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    0.82    0.93    0.94    0.93    0.94    0.96
```

## Running in parallel

[`calculate_ICC_parallel()`](https://iarcbiostat.github.io/OmicsProcessing/reference/calculate_ICC_parallel.md)
takes the same arguments and fits the features across a registered
parallel backend:

``` r

cl <- register_cluster(4)

icc_par <- calculate_ICC_parallel(
  df_icc, id_samples, id_qc,
  log_transform = "log2",
  batch = batch
)

unregister_cluster(cl)
```

## Reference

Schiffman, C., Petrick, L., Perttula, K., et al. (2019). Filtering
procedures for untargeted LC-MS metabolomics data. *BMC Bioinformatics*,
20, 334. <https://pmc.ncbi.nlm.nih.gov/articles/PMC6570933/>
