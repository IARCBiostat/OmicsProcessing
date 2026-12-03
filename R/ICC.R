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

#' @noRd
fit_icc_varcorr_row <- function(y, reps, log_transform = "none", batch_vec = NULL) {
  if (identical(log_transform, "log1p")) {
    if (any(y <= -1, na.rm = TRUE)) {
      return(c(NA_real_, NA_real_))
    }
    y <- log1p(y)
  } else if (identical(log_transform, "log2")) {
    if (any(y <= 0, na.rm = TRUE)) {
      return(c(NA_real_, NA_real_))
    }
    y <- log2(y)
  }

  if (is.null(batch_vec)) {
    keep <- is.finite(y)
    if (sum(keep) < 3L) {
      return(c(NA_real_, NA_real_))
    }
    data_i <- data.frame(y = y[keep], reps = droplevels(reps[keep]))
    mm <- tryCatch(
      nlme::lme(y ~ 1, random = ~ 1 | reps, data = data_i),
      error = function(e) NULL
    )
  } else {
    keep <- is.finite(y) & !is.na(batch_vec)
    if (sum(keep) < 3L) {
      return(c(NA_real_, NA_real_))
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

  if (!is.null(mm)) {
    as.numeric(nlme::VarCorr(mm)[1:2])
  } else {
    c(NA_real_, NA_real_)
  }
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
#' @param df A data frame where rows = features and columns = samples.
#'   Column names should be sample IDs; row names should be feature IDs.
#' @param id_samples A vector of column names or indices representing the sample columns in `df`.
#' @param id_qc A vector of column names or indices representing the quality control columns in `df`.
#' @param log_transform Character string specifying an optional transformation
#'   applied to feature intensities before fitting the mixed model: `"none"`
#'   (default), `"log1p"`, or `"log2"`. Recommended (`"log1p"` or `"log2"`) for
#'   right-skewed raw LC-MS peak areas so variance components are not dominated
#'   by extreme intensities. Features with values outside the transform domain
#'   (`<= -1` for `"log1p"`, `<= 0` for `"log2"`) return `NA`.
#' @param batch Optional vector of batch/plate labels aligned either to
#'   `c(id_samples, id_qc)`, to `colnames(df)` (length `ncol(df)`), or as a
#'   named vector covering `c(id_samples, id_qc)`. When provided (and at least
#'   two non-missing batch levels remain for a feature), fits
#'   `nlme::lme(y ~ batch, random = ~ 1 | reps)` so fixed between-batch shifts
#'   do not inflate pooled-QC technical variance and artificially depress ICC.
#'
#' @return A named numeric vector of ICC values for each row in `df` (`NA` for features where the mixed model fails to converge).
#' @export
calculate_ICC_parallel <- function(df,
                                   id_samples,
                                   id_qc,
                                   log_transform = c("none", "log1p", "log2"),
                                   batch = NULL) {
  log_transform <- match.arg(log_transform)
  batch_vec <- resolve_icc_batch(df, id_samples, id_qc, batch)

  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }

  reps <- factor(c(
    seq_along(id_samples),
    rep(length(id_samples) + 1L, length(id_qc))
  ))

  fit_row <- fit_icc_varcorr_row
  `%dopar%` <- foreach::`%dopar%`

  vars1 <- foreach::foreach(
    i = seq_len(nrow(df)),
    .packages = "nlme",
    .combine = "rbind"
  ) %dopar% {
    y_i <- c(as.numeric(df[i, id_samples]), as.numeric(df[i, id_qc]))
    fit_row(y = y_i, reps = reps, log_transform = log_transform, batch_vec = batch_vec)
  }

  if (is.null(dim(vars1))) {
    vars1 <- matrix(vars1, nrow = 1L, ncol = 2L)
  }

  # Calculate ICC, handling NA values
  ICC <- apply(vars1, 1, function(x) {
    if (any(is.na(x)) || sum(x) == 0) {
      return(NA_real_)
    } else {
      return(x[1] / sum(x))
    }
  })
  names(ICC) <- rownames(df)

  return(ICC)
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
#' @param id_samples A vector of column names or indices representing the sample columns in `df`.
#' @param id_qc A vector of column names or indices representing the quality control columns in `df`.
#' @param log_transform Character string specifying an optional transformation
#'   applied to feature intensities before fitting the mixed model: `"none"`
#'   (default), `"log1p"`, or `"log2"`. Recommended (`"log1p"` or `"log2"`) for
#'   right-skewed raw LC-MS peak areas so variance components are not dominated
#'   by extreme intensities. Features with values outside the transform domain
#'   (`<= -1` for `"log1p"`, `<= 0` for `"log2"`) return `NA`.
#' @param batch Optional vector of batch/plate labels aligned either to
#'   `c(id_samples, id_qc)`, to `colnames(df)` (length `ncol(df)`), or as a
#'   named vector covering `c(id_samples, id_qc)`. When provided (and at least
#'   two non-missing batch levels remain for a feature), fits
#'   `nlme::lme(y ~ batch, random = ~ 1 | reps)` so fixed between-batch shifts
#'   do not inflate pooled-QC technical variance and artificially depress ICC.
#'
#' @return A named numeric vector of ICC values for each row in `df` (`NA` for features where the mixed model fails to converge).
#' @export
calculate_ICC <- function(df,
                          id_samples,
                          id_qc,
                          log_transform = c("none", "log1p", "log2"),
                          batch = NULL) {
  log_transform <- match.arg(log_transform)
  batch_vec <- resolve_icc_batch(df, id_samples, id_qc, batch)

  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }

  reps <- factor(c(
    seq_along(id_samples),
    rep(length(id_samples) + 1L, length(id_qc))
  ))

  vars1 <- matrix(NA_real_, nrow = nrow(df), ncol = 2L)

  for (i in seq_len(nrow(df))) {
    y_i <- c(as.numeric(df[i, id_samples]), as.numeric(df[i, id_qc]))
    vars1[i, ] <- fit_icc_varcorr_row(
      y = y_i,
      reps = reps,
      log_transform = log_transform,
      batch_vec = batch_vec
    )
  }

  # Calculate ICC, handling NA values
  ICC <- apply(vars1, 1, function(x) {
    if (any(is.na(x)) || sum(x) == 0) {
      return(NA_real_)
    } else {
      return(x[1] / sum(x))
    }
  })

  names(ICC) <- rownames(df)

  return(ICC)
}
