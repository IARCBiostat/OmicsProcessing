#' Check the column selections for the ICC functions
#'
#' Stops if `id_samples` or `id_qc` refer to columns that are not in `df`,
#' list a column more than once, or share a column. Names and positions are
#' compared as column positions, so a mix of the two is handled.
#'
#' @noRd
check_icc_ids <- function(df, id_samples, id_qc) {
  col_label <- function(pos) {
    if (is.null(colnames(df))) as.character(pos) else colnames(df)[pos]
  }
  to_positions <- function(ids, arg) {
    if (is.factor(ids)) {
      ids <- as.character(ids)
    }
    if (is.character(ids)) {
      pos <- match(ids, colnames(df))
      missing_ids <- ids[is.na(pos)]
    } else if (is.numeric(ids)) {
      valid <- !is.na(ids) & ids >= 1 & ids <= ncol(df) & ids == floor(ids)
      missing_ids <- ids[!valid]
      pos <- as.integer(ids)
    } else {
      stop("`", arg, "` must be column names or column positions of `df`.", call. = FALSE)
    }
    if (length(missing_ids) > 0L) {
      stop(
        "`", arg, "` refers to column(s) not in `df`: ",
        paste(unique(missing_ids), collapse = ", "), ".",
        call. = FALSE
      )
    }
    repeated <- unique(pos[duplicated(pos)])
    if (length(repeated) > 0L) {
      stop(
        "`", arg, "` lists the same column more than once: ",
        paste(col_label(repeated), collapse = ", "), ".",
        call. = FALSE
      )
    }
    pos
  }

  pos_samples <- to_positions(id_samples, "id_samples")
  pos_qc <- to_positions(id_qc, "id_qc")

  shared <- intersect(pos_samples, pos_qc)
  if (length(shared) > 0L) {
    stop(
      "`id_samples` and `id_qc` must not share columns. Found in both: ",
      paste(col_label(shared), collapse = ", "), ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' @noRd
resolve_icc_batch <- function(df, id_samples, id_qc, batch) {
  if (is.null(batch)) {
    return(NULL)
  }
  n_total <- length(id_samples) + length(id_qc)
  if (length(batch) == n_total) {
    return(as.factor(batch))
  }
  if (!is.null(names(batch)) && is.character(id_samples) && is.character(id_qc) &&
      all(c(id_samples, id_qc) %in% names(batch))) {
    return(as.factor(batch[c(id_samples, id_qc)]))
  }
  if (length(batch) == ncol(df)) {
    idx <- if (is.character(id_samples) || is.character(id_qc)) {
      c(
        if (is.character(id_samples)) match(id_samples, colnames(df)) else id_samples,
        if (is.character(id_qc)) match(id_qc, colnames(df)) else id_qc
      )
    } else {
      c(id_samples, id_qc)
    }
    if (anyNA(idx)) {
      stop("Some `id_samples` or `id_qc` columns were not found in `df`.")
    }
    return(as.factor(batch[idx]))
  }
  stop(
    "`batch` must have length `length(id_samples) + length(id_qc)` (", n_total,
    "), length `ncol(df)` (", ncol(df), "), or be a named vector covering `c(id_samples, id_qc)`."
  )
}

#' Fit the ICC mixed model for one feature
#'
#' Returns `c(between-variance, residual-variance, reason code)`. The reason
#' code says why the variances are `NA`, so the calling function can report
#' it; nothing is printed here because output from parallel workers is lost.
#' Codes: 0 = fitted, 1 = values outside the log domain, 2 = fewer than 3
#' usable values, 3 = model could not be fitted. `icc_from_fits()` adds
#' 4 = variance could not be estimated.
#'
#' This function is sent to parallel workers on its own, so it must not rely
#' on other objects from the package.
#'
#' @noRd
fit_icc_varcorr_row <- function(y, reps, log_transform = "none", batch_vec = NULL) {
  failed <- function(code) c(NA_real_, NA_real_, code)

  if (identical(log_transform, "log1p")) {
    if (any(y <= -1, na.rm = TRUE)) {
      return(failed(1))
    }
    y <- log1p(y)
  } else if (identical(log_transform, "log2")) {
    if (any(y <= 0, na.rm = TRUE)) {
      return(failed(1))
    }
    y <- log2(y)
  }

  if (is.null(batch_vec)) {
    keep <- is.finite(y)
    if (sum(keep) < 3L) {
      return(failed(2))
    }
    data_i <- data.frame(y = y[keep], reps = droplevels(reps[keep]))
    mm <- tryCatch(
      nlme::lme(y ~ 1, random = ~ 1 | reps, data = data_i),
      error = function(e) NULL
    )
  } else {
    keep <- is.finite(y) & !is.na(batch_vec)
    if (sum(keep) < 3L) {
      return(failed(2))
    }
    b_sub <- droplevels(batch_vec[keep])
    data_i <- data.frame(y = y[keep], reps = droplevels(reps[keep]), batch = b_sub)
    mm <- tryCatch(
      {
        if (nlevels(b_sub) >= 2L) {
          nlme::lme(y ~ batch, random = ~ 1 | reps, data = data_i)
        } else {
          nlme::lme(y ~ 1, random = ~ 1 | reps, data = data_i)
        }
      },
      error = function(e) NULL
    )
  }

  if (is.null(mm)) {
    return(failed(3))
  }
  c(as.numeric(nlme::VarCorr(mm)[1:2]), 0)
}

#' Turn per-feature fits into ICC values and report the features that failed
#'
#' `fits` has one row per feature: between-variance, residual-variance and a
#' reason code. Issues a single warning listing the `NA` features by reason.
#'
#' @noRd
icc_from_fits <- function(fits, feature_names, log_transform) {
  if (is.null(dim(fits))) {
    fits <- matrix(fits, nrow = 1L)
  }
  between <- fits[, 1L]
  total <- between + fits[, 2L]
  reason <- fits[, 3L]

  icc <- ifelse(is.na(total) | total == 0, NA_real_, between / total)
  reason[reason == 0 & is.na(icc)] <- 4

  if (is.null(feature_names)) {
    feature_names <- as.character(seq_along(icc))
  }

  if (anyNA(icc)) {
    labels <- c(
      paste0("values outside the ", log_transform, " domain"),
      "fewer than 3 usable values",
      "model could not be fitted",
      "variance could not be estimated"
    )
    codes <- c(1, 2, 3, 4)
    parts <- character(0)
    for (k in seq_along(codes)) {
      hit <- feature_names[reason == codes[k]]
      if (length(hit) > 0L) {
        shown <- if (length(hit) > 5L) paste0(paste(hit[1:5], collapse = ", "), ", ...") else paste(hit, collapse = ", ")
        parts <- c(parts, paste0(labels[k], " (", length(hit), "): ", shown))
      }
    }
    warning(
      "ICC could not be calculated for ", sum(is.na(icc)), " of ", length(icc),
      " feature(s), which are returned as NA. ", paste(parts, collapse = "; "), ".",
      call. = FALSE
    )
  }

  names(icc) <- feature_names
  icc
}

#' Calculate Intraclass Correlation Coefficient (ICC) in Parallel
#'
#' Calculates the Intraclass Correlation Coefficient (ICC) for a set of samples
#' and quality controls using a linear mixed-effects model executed across a
#' registered \pkg{foreach} backend (or sequentially if none is registered).
#'
#' Note that, unlike most functions in \pkg{OmicsProcessing}, \code{df} is
#' oriented with **features in rows and samples in columns** (matching the
#' reference implementation).
#'
#' From: \url{https://pmc.ncbi.nlm.nih.gov/articles/PMC6570933/}
#' Based on: \url{https://github.com/courtneyschiffman/Metabolomics-Filtering/blob/master/ICC.R}
#'
#' @inheritParams calculate_ICC
#' @inheritSection calculate_ICC Supplying batch
#'
#' @return A named numeric vector with one ICC value per row of `df`. A feature
#'   whose ICC cannot be calculated is `NA`, and a single warning lists those
#'   features by reason: values outside the log domain, fewer than 3 usable
#'   values, model could not be fitted, or variance could not be estimated.
#' @importFrom foreach %dopar%
#' @export
calculate_ICC_parallel <- function(df,
                                   id_samples,
                                   id_qc,
                                   log_transform = c("none", "log1p", "log2"),
                                   batch = NULL) {
  log_transform <- match.arg(log_transform)
  check_icc_ids(df, id_samples, id_qc)
  batch_vec <- resolve_icc_batch(df, id_samples, id_qc, batch)

  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }

  reps <- factor(c(
    seq_along(id_samples),
    rep(length(id_samples) + 1L, length(id_qc))
  ))

  fit_row <- fit_icc_varcorr_row

  fits <- foreach::foreach(
    i = seq_len(nrow(df)),
    .packages = "nlme",
    .combine = "rbind"
  ) %dopar% {
    y_i <- c(as.numeric(df[i, id_samples]), as.numeric(df[i, id_qc]))
    fit_row(y = y_i, reps = reps, log_transform = log_transform, batch_vec = batch_vec)
  }

  # The failures are reported here, not in the workers, whose output is lost
  icc_from_fits(fits, rownames(df), log_transform)
}

#' Calculate Intraclass Correlation Coefficient (ICC)
#'
#' Calculates the Intraclass Correlation Coefficient (ICC) for a set of samples
#' and quality controls using a linear mixed-effects model.
#'
#' Note that, unlike most functions in \pkg{OmicsProcessing}, \code{df} is
#' oriented with **features in rows and samples in columns** (matching the
#' reference implementation).
#'
#' From: \url{https://pmc.ncbi.nlm.nih.gov/articles/PMC6570933/}
#' Based on: \url{https://github.com/courtneyschiffman/Metabolomics-Filtering/blob/master/ICC.R}
#'
#' @param df A data frame where rows = features and columns = samples.
#'   Column names should be sample IDs; row names should be feature IDs.
#' @param id_samples Column names or indices of the study sample columns in
#'   `df` (one column per subject). Must not include QC columns.
#' @param id_qc Column names or indices of the pooled quality control columns
#'   in `df`. Must not include sample columns. An error is raised if
#'   `id_samples` and `id_qc` share a column, list a column twice, or refer to
#'   a column that is not in `df`.
#' @param log_transform Character string specifying an optional transformation
#'   applied to feature intensities before fitting the mixed model: `"none"`
#'   (default), `"log1p"`, or `"log2"`. Recommended (`"log1p"` or `"log2"`) for
#'   right-skewed raw LC-MS peak areas so variance components are not dominated
#'   by extreme intensities. Features with values outside the transform domain
#'   (`<= -1` for `"log1p"`, `<= 0` for `"log2"`) return `NA`, with a warning.
#' @param batch Optional vector of batch (or plate) labels: one label per
#'   selected column, in the order `c(id_samples, id_qc)`. That is, the labels
#'   for the sample columns first, then the labels for the QC columns, each in
#'   the order the columns are listed in `id_samples` and `id_qc`. This is not
#'   necessarily the column order of `df`, and names on `batch` are not used to
#'   match labels to columns. See the section on supplying `batch`.
#'   When given, batch is added to the model as a fixed effect
#'   (`y ~ batch`), so a shift between batches is not counted as technical
#'   variance. A feature with fewer than two batches left after removing
#'   missing values is fitted without it.
#'
#' @section Supplying batch:
#' The labels in `batch` must follow the order `c(id_samples, id_qc)`. The
#' safest way to build it is to look the labels up by column name:
#' \preformatted{
#' cols  <- c(id_samples, id_qc)
#' batch <- meta$batch[match(cols, meta$sample_id)]
#' }
#' Do not pass a metadata column as it is unless the columns of `df` are
#' already arranged with all samples first and all QCs after them. When QC
#' columns sit between sample columns, as in run-order data, labels taken in
#' `df` column order are assigned to the wrong columns. No error is raised and
#' the resulting ICC values are too low.
#'
#' @return A named numeric vector with one ICC value per row of `df`. A feature
#'   whose ICC cannot be calculated is `NA`, and a single warning lists those
#'   features by reason: values outside the log domain, fewer than 3 usable
#'   values, model could not be fitted, or variance could not be estimated.
#' @export
calculate_ICC <- function(df,
                          id_samples,
                          id_qc,
                          log_transform = c("none", "log1p", "log2"),
                          batch = NULL) {
  log_transform <- match.arg(log_transform)
  check_icc_ids(df, id_samples, id_qc)
  batch_vec <- resolve_icc_batch(df, id_samples, id_qc, batch)

  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }

  reps <- factor(c(
    seq_along(id_samples),
    rep(length(id_samples) + 1L, length(id_qc))
  ))

  fits <- matrix(NA_real_, nrow = nrow(df), ncol = 3L)

  for (i in seq_len(nrow(df))) {
    y_i <- c(as.numeric(df[i, id_samples]), as.numeric(df[i, id_qc]))
    fits[i, ] <- fit_icc_varcorr_row(
      y = y_i,
      reps = reps,
      log_transform = log_transform,
      batch_vec = batch_vec
    )
  }

  icc_from_fits(fits, rownames(df), log_transform)
}
