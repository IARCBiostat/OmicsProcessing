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
#'
#' @return A named numeric vector of ICC values for each row in `df` (`NA` for features where the mixed model fails to converge).
#' @export
calculate_ICC_parallel <- function(df, id_samples, id_qc) {
  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }

  `%dopar%` <- foreach::`%dopar%`

  vars1 <- foreach::foreach(
    i = seq_len(nrow(df)),
    .packages = "nlme",
    .combine = "rbind"
  ) %dopar% {
    reps <- factor(c(
      seq_along(id_samples),
      rep(length(id_samples) + 1L, length(id_qc))
    ))

    # Create a data frame
    data <- data.frame(
      y = c(
        as.numeric(df[i, id_samples]),
        as.numeric(df[i, id_qc])
      ),
      reps = reps
    )

    # Fit the linear mixed-effects model
    mm <- tryCatch(
      nlme::lme(
        y ~ 1,
        random = ~ 1 | reps,
        data = data,
        na.action = stats::na.omit
      ),
      error = function(e) NULL
    )

    if (!is.null(mm)) {
      as.numeric(nlme::VarCorr(mm)[1:2])
    } else {
      c(NA_real_, NA_real_)
    }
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
#'
#' @return A named numeric vector of ICC values for each row in `df` (`NA` for features where the mixed model fails to converge).
#' @export
calculate_ICC <- function(df, id_samples, id_qc) {
  if (nrow(df) == 0L) {
    return(stats::setNames(numeric(0), character(0)))
  }

  vars1 <- matrix(NA_real_, nrow = nrow(df), ncol = 2L) # Initialize vars1

  for (i in seq_len(nrow(df))) {
    reps <- factor(c(
      seq_along(id_samples),
      rep(length(id_samples) + 1L, length(id_qc))
    ))

    # Create a data frame
    data <- data.frame(
      y = c(
        as.numeric(df[i, id_samples]),
        as.numeric(df[i, id_qc])
      ),
      reps = reps
    )

    # Fit the linear mixed-effects model
    mm <- tryCatch({
      nlme::lme(
        y ~ 1,
        random = ~ 1 | reps,
        data = data,
        na.action = stats::na.omit
      )
    }, error = function(e) {
      cat("Error in iteration", i, ":", conditionMessage(e), "\n")
      return(NULL)
    })

    if (!is.null(mm)) {
      # Return variance components
      vars1[i, ] <- as.numeric(nlme::VarCorr(mm)[1:2])
    } else {
      vars1[i, ] <- c(NA_real_, NA_real_)
    }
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
