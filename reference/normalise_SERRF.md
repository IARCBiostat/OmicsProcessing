# SERRF Normalization

Applies the SERRF (Systematic Error Removal using Random Forest)
normalization method to remove unwanted technical variation (Fan et al.,
2019, *Analytical Chemistry*, 91(5):3590–3596,
<https://doi.org/10.1021/acs.analchem.8b05592>).

## Usage

``` r
normalise_SERRF(
  df,
  target_cols = NULL,
  is_qc = NULL,
  strata_col = NULL,
  num_screen_SERRF = 10,
  seed = 0,
  num_threads = 1L,
  scale_mode = c("multiplicative", "additive"),
  feature_group = NULL,
  feature_rt = NULL,
  exclude_rt_window = 0,
  return_diagnostics = FALSE
)
```

## Arguments

- df:

  A data frame or tibble.

- target_cols:

  Feature columns to normalize (character vector or selector passed to
  `resolve_target_cols`). At least 2 features are required.

- is_qc:

  Logical vector indicating which rows are QC samples. Must be the same
  length as the number of rows in `df` with no `NA` values.

- strata_col:

  Name of the column containing batch/strata IDs. If `NULL`, a dummy
  single-level strata is created so all samples are treated as one
  batch. When provided, the column must exist in `df` with no `NA`
  values.

- num_screen_SERRF:

  Number of correlated features to use in model fitting. Default is 10.
  Must be a single positive integer. If it exceeds the number of
  available predictor features (`length(target_cols) - 1`), it is capped
  to that number with a warning.

- seed:

  A single number (default `0`) from which a separate seed is derived
  for each feature and batch, or `NULL` to use the session's
  random-number stream. See the section on seeds.

- num_threads:

  Positive integer number of CPU threads passed to
  [`ranger::ranger()`](http://imbs-hl.github.io/ranger/reference/ranger.md)
  and [`predict()`](https://rdrr.io/r/stats/predict.html). Default is
  `1L` to prevent oversubscription on shared HPC/SLURM systems.

- scale_mode:

  Character string specifying how SERRF drift predictions and
  batch-median alignments are applied: `"multiplicative"` (default; the
  original Fan et al. 2019 ratio formulation for strictly positive raw
  intensities) or `"additive"` (subtractive drift removal and additive
  batch-median alignment, recommended for `log1p`/`log2`-transformed or
  signed features where multiplicative ratios can distort values near
  zero or divide by zero).

- feature_group:

  Optional vector (named by feature names in `target_cols`, or unnamed
  of length `length(target_cols)`) assigning features to
  compound/cluster groups. Predictors sharing the same non-`NA` group as
  the target feature are excluded from SERRF predictor screening to
  prevent degenerate-ion leakage. A named vector is matched by name. A
  target feature with no entry is treated as ungrouped, and a warning
  lists such features.

- feature_rt:

  Optional numeric vector of retention times (named by feature names in
  `target_cols`, or unnamed of length `length(target_cols)`). Used when
  `exclude_rt_window > 0`; if `NULL` and `exclude_rt_window > 0`,
  retention times are parsed automatically from `"mass@rt"` names via
  [`parse_mass_rt()`](https://iarcbiostat.github.io/OmicsProcessing/reference/parse_mass_rt.md).

- exclude_rt_window:

  Non-negative numeric scalar (default `0`, disabled). When `> 0`,
  candidate predictors whose retention time falls within
  `+/- exclude_rt_window` of the target feature are excluded from SERRF
  predictor screening.

- return_diagnostics:

  Logical scalar (default `FALSE`). When `TRUE`,
  [`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md)
  is also run and its result is returned alongside the normalised data.
  This changes two things: the function returns a list instead of a data
  frame, and it takes about six times as long, because the normalisation
  is fitted five more times. See the section on diagnostics.

## Value

With `return_diagnostics = FALSE` (default), the normalised data frame.
With `return_diagnostics = TRUE`, a list with two elements:
`df_normalised`, the same normalised data frame, and `diagnostics`, the
output of
[`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md).

## Details

With a numeric `seed`, the result is repeatable and does not depend on
the order of the columns or on `num_threads`: each feature and batch
gets its own seed derived from `seed`, and the selected predictors are
sorted by name before fitting. See the section on seeds.

### Sample size and stratum recommendations

Fan et al. (2019, <https://doi.org/10.1021/acs.analchem.8b05592>)
designed SERRF for large-scale untargeted metabolomics studies
(typically \\N \ge 500\\ total injections with frequent interspersed
pooled QC samples). Each stratum strictly requires at least 2 QC samples
and 2 non-QC study samples to compute Spearman screening correlations
and fit random forest models. In addition, `normalise_SERRF()` emits
warnings when:

- any stratum has fewer than 8 QC samples or fewer than 5 non-QC study
  samples (underpowered per-batch screening and RF fitting), or

- the total dataset has fewer than 500 rows (`nrow(df) < 500`).

On smaller cohorts or batches, verify generalisation using held-out QC
cross-validation (e.g.
[`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md))
rather than in-sample QC RSD alone.

### Co-eluting degenerate-ion exclusion

On unclustered untargeted LC-MS peak tables, a compound's own
\\^{13}\mathrm{C}\\ isotopes, adducts, and in-source fragments share
nearly identical retention times and correlate strongly (\\r \ge 0.90\\)
in both QC and biological study samples. Including a feature's own
degenerate ions as SERRF predictors can absorb genuine biological
variation into the predicted drift. Supply `feature_group` (e.g. from
adduct/isotope grouping or retention-time clustering) and/or
`exclude_rt_window` (with `feature_rt` or auto-parsed `"mass@rt"`
feature names) to exclude co-eluting or same-compound predictors when
fitting each target feature.

## Seeds and the random-number state

- Numeric `seed` (default `0`):

  The result is repeatable. The session's random-number state is the
  same after the call as before it, so later random steps in a script
  are not affected by this function.

- `seed = NULL`:

  The function draws from the session's random-number stream and
  advances it. Repeated calls give different results; call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) first to make one
  repeatable.

Version 1.3.1 and earlier called `set.seed(seed)` and left the session
in that state, so a later unseeded step in the same script can now give
different numbers. For a given `seed`, the normalised values also differ
slightly from those of version 1.3.1 and earlier, by about as much as
choosing a different seed, because seeds are now set per feature and
batch.

## Returning diagnostics

With `return_diagnostics = TRUE` the return value is a list, not a data
frame, so code written for the default needs `$df_normalised`:


    out <- normalise_SERRF(df, ...)                             # a data frame
    res <- normalise_SERRF(df, ..., return_diagnostics = TRUE)  # a list
    out <- res$df_normalised                                    # the same data frame
    res$diagnostics                                             # held-out QC evaluation

The diagnostics come from
[`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md),
which repeats the whole normalisation once per fold (five by default) on
subsets of the QC samples. Expect roughly six times the run time of the
default. To choose the number of folds, or to evaluate without
normalising again, call
[`evaluate_serrf_cvrsd()`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md)
directly.

## References

Fan, S., Kind, T., Cajka, T., Hazen, S. L., Tang, W. H. W.,
Kaddurah-Daouk, R., Irvin, M. R., Arnett, D. K., Barupal, D. K., &
Fiehn, O. (2019). Systematic Error Removal Using Random Forest for
Normalizing Large-Scale Untargeted Lipidomics Data. *Analytical
Chemistry*, 91(5), 3590–3596.
<https://doi.org/10.1021/acs.analchem.8b05592>

## See also

[`evaluate_serrf_cvrsd`](https://iarcbiostat.github.io/OmicsProcessing/reference/evaluate_serrf_cvrsd.md)
