#' Run Random Forest Imputation with Optional Parallelization
#'
#' This function performs missing value imputation using the \code{missForest} package
#' on a subset of columns in a data frame. Column selection can be explicit or based on a
#' regular expression, using \code{\link{resolve_target_cols}} internally.
#'
#' The function supports optional parallel execution via \code{missForest}'s \code{parallelize}
#' argument. Parallel execution needs both \code{parallelize} (\code{"variables"} or
#' \code{"forests"}) and \code{n_cores} above 1 in \code{control_RF}. \code{n_cores} defaults to
#' \code{1}, so setting \code{parallelize} alone runs sequentially and gives a warning. In
#' version 1.3.1 and earlier, \code{n_cores} defaulted to all detected cores.
#'
#' @param df A data frame containing the data to be imputed. Only non-QC rows should be passed here.
#' @param target_cols A character vector of column names or a regex string to identify columns to impute.
#' @param control_RF A named list of additional or overriding arguments passed to \code{missForest::missForest()}.
#'                   Also supports an internal control argument \code{n_cores} (numeric, default \code{1L}),
#'                   used to determine parallelism when \code{parallelize} is not \code{"no"}.
#'
#'   Accepted entries include (see \code{missForest::missForest} for details):
#'   \describe{
#'     \item{\code{mtry}}{Number of variables randomly sampled at each split.}
#'     \item{\code{ntree}}{Number of trees to grow.}
#'     \item{\code{maxiter}}{Maximum number of imputation iterations.}
#'     \item{\code{parallelize}}{Character string: "no", "variables", or "forests". Enables parallelization.}
#'     \item{\code{variablewise}}{Logical. If TRUE (default), per-feature out-of-bag error is computed and returned as scale-invariant NRMSE.}
#'     \item{\code{verbose}}{Logical. If TRUE, progress messages are printed.}
#'     \item{\code{replace}}{Logical. Whether sampling of observations is done with replacement.}
#'     \item{\code{classwt}, \code{cutoff}, \code{strata}, \code{sampsize}, etc.}{Other optional arguments passed to \code{randomForest::randomForest}.}
#'     \item{\code{n_cores}}{(Internal) Number of CPU cores to use if \code{parallelize} is not "no" (default \code{1L}). Removed before calling \code{missForest()}.}
#'   }
#'
#' @return A list with three components:
#' \describe{
#'   \item{imputed}{A data frame of the same shape as the input subset, with imputed values.}
#'   \item{oob}{A named numeric vector of scale-invariant per-feature out-of-bag
#'     normalised root mean squared errors (\code{NRMSE = sqrt(MSE / var_obs)})
#'     derived from \code{missForest}'s per-variable OOB MSE when
#'     \code{variablewise = TRUE}. Values of \code{0} indicate zero OOB error
#'     (or no missing values in that feature); \code{NA} indicates the OOB error
#'     could not be computed (e.g., zero-variance observed column).}
#'   \item{oob_mse}{A named numeric vector of the raw per-feature out-of-bag
#'     errors as returned by \code{missForest} (the mean squared error for
#'     numeric features when \code{variablewise = TRUE}). This is the value
#'     that \code{oob} held in version 1.3.1 and earlier.}
#' }
#'
#' @seealso \code{\link[missForest]{missForest}}, \code{\link{resolve_target_cols}},
#'   \code{register_cluster}, \code{unregister_cluster}
#'
#' @examples
#' \dontrun{
#' df <- data.frame(a = c(1, NA, 3), b = c(4, 5, NA))
#'
#' # Default imputation on selected columns
#' run_rf_imputation(df, target_cols = c("a", "b"))
#'
#' # Use regex to select columns and customize RF parameters
#' run_rf_imputation(
#'     df,
#'     target_cols = "^a|b$",
#'     control_RF = list(ntree = 200, mtry = 1, parallelize = "variables", n_cores = 2)
#' )
#' }
#'
#' @export
run_rf_imputation <- function(df, target_cols, control_RF = list()) {
    target_cols <- resolve_target_cols(df, target_cols)
    xmis_df <- as.data.frame(df[, target_cols, drop = FALSE])
    check_dataframe_validity(xmis_df)
    rf_defaults <- list(
        xmis = xmis_df,
        parallelize = "no",
        mtry = max(1L, floor(sqrt(length(target_cols)))),
        ntree = 100,
        maxiter = 10,
        variablewise = TRUE,
        verbose = TRUE,
        n_cores = 1L
    )
    rf_args_full <- utils::modifyList(rf_defaults, control_RF)

    n_cores <- rf_args_full$n_cores
    if (is.null(n_cores) || !is.numeric(n_cores) || length(n_cores) != 1L || is.na(n_cores) || n_cores <= 1) {
        if (!identical(rf_args_full$parallelize, "no")) {
            warning(
                "`parallelize = \"", rf_args_full$parallelize, "\"` was requested but `n_cores` is ",
                "not set to a value above 1, so missForest runs sequentially. Set `n_cores` in ",
                "`control_RF` to run in parallel, for example `n_cores = 4`.",
                call. = FALSE
            )
        }
        n_cores <- 1L
        rf_args_full$parallelize <- "no"
    }

    if (rf_args_full$parallelize != "no") {
        n_cores <- min(as.integer(n_cores), length(target_cols))
        cl <- register_cluster(n_cores)
        on.exit(unregister_cluster(cl), add = TRUE)
        message(paste0("Running missForest::missForest in parallel with ", n_cores, " cores."))
    } else {
        cl <- NULL
        message("Running missForest::missForest in sequential mode (parallelize = 'no').")
    }

    rf_args <- filter_function_args(rf_args_full, missForest::missForest)

    rf_result <- do.call(missForest::missForest, rf_args)

    oob <- rf_result$OOBerror
    if (!is.null(oob) && is.matrix(oob) && nrow(oob) > 0 && ncol(oob) == length(target_cols)) {
        # fallback if it's a matrix (older missForest versions)
        raw_oob <- stats::setNames(as.numeric(oob[nrow(oob), ]), target_cols)
    } else if (!is.null(oob) && is.numeric(oob) && !is.matrix(oob) && length(oob) == length(target_cols)) {
        raw_oob <- stats::setNames(as.numeric(oob), target_cols)
    } else {
        warning("No valid OOBError returned from missForest.")
        raw_oob <- stats::setNames(rep(NA_real_, length(target_cols)), target_cols)
    }

    # missForest(..., variablewise = TRUE) returns raw per-variable MSE for numeric columns;
    # convert to scale-invariant per-feature NRMSE = sqrt(MSE / var_obs)
    if (isTRUE(rf_args_full$variablewise)) {
        obs_vars <- vapply(
            target_cols,
            function(col) stats::var(xmis_df[[col]], na.rm = TRUE),
            numeric(1)
        )
        feature_oob <- vapply(
            seq_along(target_cols),
            function(idx) {
                mse <- raw_oob[[idx]]
                v <- obs_vars[[idx]]
                if (is.na(mse)) {
                    return(NA_real_)
                }
                if (mse == 0) {
                    return(0)
                }
                if (is.na(v) || !is.finite(v) || v <= 0) {
                    return(NA_real_)
                }
                sqrt(pmax(mse, 0) / v)
            },
            numeric(1)
        )
        names(feature_oob) <- target_cols
    } else {
        feature_oob <- raw_oob
    }

    list(imputed = rf_result$ximp, oob = feature_oob, oob_mse = raw_oob)
}

#' @noRd
sample_skewness <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3L) {
        return(0)
    }
    s <- stats::sd(x)
    if (is.na(s) || s == 0) {
        return(0)
    }
    mean(((x - mean(x)) / s)^3)
}

#' @noRd
should_log_transform_lcmd <- function(x_obs, log_transform = c("auto", "always", "never")) {
    log_transform <- match.arg(log_transform)
    if (identical(log_transform, "never")) {
        return(FALSE)
    }
    if (identical(log_transform, "always")) {
        if (any(x_obs <= 0)) {
            stop("LCMD imputation failed: `log_transform = \"always\"` requires all observed values to be strictly positive (> 0).")
        }
        return(TRUE)
    }
    if (!all(x_obs > 0) || length(x_obs) < 3L) {
        return(FALSE)
    }
    s <- stats::sd(x_obs)
    if (is.na(s) || s == 0) {
        return(FALSE)
    }
    skew_raw <- sample_skewness(x_obs)
    skew_log <- sample_skewness(log(x_obs))
    isTRUE(skew_raw > 1 && abs(skew_log) < abs(skew_raw))
}

#' @noRd
impute_minprob_col <- function(work, na_idx, q = 0.01, tune.sigma = 0.3) {
    x_obs <- work[-na_idx]
    q_low <- stats::quantile(x_obs, probs = q, na.rm = TRUE, names = FALSE)
    sd_col <- stats::sd(x_obs)
    if (is.na(sd_col) || sd_col == 0) {
        return(rep(q_low, length(na_idx)))
    }
    stats::rnorm(length(na_idx), mean = q_low, sd = sd_col * tune.sigma)
}

#' Feature-wise (column-wise) LCMD imputation on a samples x features matrix
#' @noRd
impute_lcmd_columnwise <- function(mat,
                                   method.MNAR = "QRILC",
                                   tune.sigma = 0.3,
                                   q = 0.01,
                                   log_transform = c("auto", "always", "never"),
                                   fallback_minprob = TRUE) {
    log_transform <- match.arg(log_transform)
    if (!method.MNAR %in% c("QRILC", "MinProb", "MinDet")) {
        stop("LCMD imputation failed: unsupported `method.MNAR` ('", method.MNAR, "'). Choose from: QRILC, MinProb, MinDet.")
    }

    all_na_cols <- apply(mat, 2L, function(col) all(is.na(col)))
    if (any(all_na_cols)) {
        col_names <- colnames(mat)
        if (is.null(col_names)) col_names <- as.character(seq_len(ncol(mat)))
        stop(
            "LCMD imputation failed: target column(s) entirely missing: ",
            paste(col_names[all_na_cols], collapse = ", ")
        )
    }

    for (j in seq_len(ncol(mat))) {
        x <- mat[, j]
        na_idx <- which(is.na(x))
        if (length(na_idx) == 0L) {
            next
        }

        x_obs <- x[-na_idx]
        all_pos <- all(x_obs > 0)
        use_log <- should_log_transform_lcmd(x_obs, log_transform)

        impute_one_col <- function(in_log) {
            work <- if (in_log) log(x) else x
            w_obs <- work[-na_idx]
            w_sd <- stats::sd(w_obs)
            p_na <- length(na_idx) / length(work)

            if (identical(method.MNAR, "MinDet")) {
                imp <- rep(stats::quantile(w_obs, probs = q, na.rm = TRUE, names = FALSE), length(na_idx))
            } else if (identical(method.MNAR, "MinProb")) {
                imp <- impute_minprob_col(work, na_idx, q = q, tune.sigma = tune.sigma)
            } else {
                imp <- NULL
                if (length(w_obs) >= 2L && !is.na(w_sd) && w_sd > 0 && p_na < 0.99) {
                    imp <- tryCatch(
                        {
                            res_q <- imputeLCMD::impute.QRILC(matrix(work, ncol = 1L), tune.sigma = tune.sigma)[[1L]]
                            res_q[na_idx, 1L]
                        },
                        error = function(e) NULL
                    )
                }
                if (is.null(imp) || any(!is.finite(imp))) {
                    if (isTRUE(fallback_minprob)) {
                        imp <- impute_minprob_col(work, na_idx, q = q, tune.sigma = tune.sigma)
                    } else if (is.na(w_sd) || w_sd == 0) {
                        imp <- rep(w_obs[1L], length(na_idx))
                    } else {
                        col_lbl <- if (!is.null(colnames(mat))) colnames(mat)[j] else as.character(j)
                        stop("LCMD imputation failed: QRILC failed for column '", col_lbl, "'.")
                    }
                }
            }

            if (in_log) exp(imp) else imp
        }

        imp_vals <- impute_one_col(use_log)

        # Safety net: strictly positive inputs in auto mode must never receive <= 0 draws
        if (identical(log_transform, "auto") && !use_log && all_pos && any(imp_vals <= 0)) {
            imp_vals <- impute_one_col(TRUE)
        }

        mat[na_idx, j] <- imp_vals
    }

    mat
}

#' Run LCMD Imputation (Feature-Wise)
#'
#' Performs feature-wise (column-wise) left-censored missing data (LCMD)
#' imputation on a \code{samples x features} data frame. Each feature column is
#' imputed independently from its own lower tail via QRILC
#' (\code{imputeLCMD::impute.QRILC()}), column-wise \code{"MinProb"}, or
#' column-wise \code{"MinDet"}, avoiding both sample-vs-feature orientation
#' mismatches and cross-feature scale contamination.
#'
#' When \code{log_transform = "auto"} (default), strictly positive,
#' right-skewed raw-intensity features (or strictly positive features where
#' native-scale QRILC would draw non-positive values) are automatically imputed
#' on the natural-log scale and back-transformed with \code{exp()}, guaranteeing
#' strictly positive imputed intensities below the feature's lower tail.
#'
#' @param df A data frame containing the data to impute (rows = samples, columns = features).
#' @param target_cols A character vector of column names (or regex) to be imputed.
#' @param control_LCMD A named list of optional arguments:
#'   \describe{
#'     \item{\code{mode}}{\code{"column-wise"} (default) imputes each feature
#'       independently as described above. \code{"overall"} passes the whole
#'       table to \code{imputeLCMD::impute.MAR.MNAR()} with every missing value
#'       treated as left-censored, which is the method used in version 1.3.1
#'       and earlier. See the section on imputation modes.}
#'     \item{\code{method.MNAR}}{MNAR imputation method. With
#'       \code{mode = "column-wise"}: \code{"QRILC"} (default),
#'       \code{"MinProb"}, or \code{"MinDet"}. With \code{mode = "overall"}:
#'       any method accepted by \code{imputeLCMD::impute.MAR.MNAR()}.}
#'     \item{\code{method.MAR}}{Used only with \code{mode = "overall"}, where it
#'       is forwarded to \code{imputeLCMD::impute.MAR.MNAR()}. With
#'       \code{mode = "column-wise"} it has no effect and a warning is issued
#'       if it is supplied.}
#'     \item{\code{tune.sigma}}{Numeric SD scaling factor for QRILC / column-wise MinProb (default \code{0.3}). Column-wise mode only.}
#'     \item{\code{q}}{Lower-tail quantile used by \code{"MinProb"} / \code{"MinDet"} (default \code{0.01}). Column-wise mode only.}
#'     \item{\code{log_transform}}{One of \code{"auto"} (default), \code{"always"}, or \code{"never"} controlling log-space imputation for strictly positive right-skewed features. Column-wise mode only.}
#'   }
#'   With \code{mode = "overall"}, any further entries accepted by
#'   \code{imputeLCMD::impute.MAR.MNAR()} are forwarded to it.
#'
#' @section Imputation modes:
#' Two modes are available through \code{control_LCMD$mode}.
#'
#' \code{"column-wise"} (the default from version 1.4.0) imputes each feature
#' from its own lower tail and can work on the log scale, so strictly positive
#' intensities never receive non-positive values.
#'
#' \code{"overall"} is the method used in version 1.3.1 and earlier. The whole
#' table is passed to \code{imputeLCMD::impute.MAR.MNAR()} on its original
#' scale. On raw-scale intensities this can produce negative values. Use it to
#' reproduce results obtained with version 1.3.1 or earlier: with the same
#' data, options and random seed, it returns the same values.
#'
#' @return A data frame of the same shape, column names, and row names as the
#'   selected subset of \code{df}, with missing values imputed.
#' @export
run_lcmd_imputation <- function(df, target_cols, control_LCMD = list()) {
    target_cols <- resolve_target_cols(df, target_cols)

    data_to_impute <- df[, target_cols, drop = FALSE]
    check_dataframe_validity(data_to_impute)

    mode <- control_LCMD$mode
    if (is.null(mode)) {
        mode <- "column-wise"
    }
    if (!is.character(mode) || length(mode) != 1L || !mode %in% c("column-wise", "overall")) {
        stop("LCMD imputation failed: invalid `mode`. Choose from: column-wise, overall.")
    }
    control_LCMD$mode <- NULL

    if (identical(mode, "overall")) {
        return(run_lcmd_overall(data_to_impute, target_cols, control_LCMD))
    }

    default_args <- list(
        method.MAR = "KNN",
        method.MNAR = "QRILC",
        tune.sigma = 0.3,
        q = 0.01,
        log_transform = "auto"
    )
    cfg <- utils::modifyList(default_args, control_LCMD)

    if (!cfg$method.MAR %in% c("KNN", "MLE", "SVD")) {
        stop("LCMD imputation failed: invalid `method.MAR` ('", cfg$method.MAR, "'). Choose from: KNN, MLE, SVD.")
    }
    if (!cfg$method.MNAR %in% c("QRILC", "MinProb", "MinDet")) {
        stop("LCMD imputation failed: invalid `method.MNAR` ('", cfg$method.MNAR, "'). Choose from: QRILC, MinProb, MinDet.")
    }
    if (!cfg$log_transform %in% c("auto", "always", "never")) {
        stop("LCMD imputation failed: invalid `log_transform` ('", cfg$log_transform, "'). Choose from: auto, always, never.")
    }

    # Tell the user about entries that the column-wise engine does not use
    ignored_args <- setdiff(names(control_LCMD), c("method.MNAR", "tune.sigma", "q", "log_transform"))
    if (length(ignored_args) > 0L) {
        warning(
            "`control_LCMD` entries with no effect when `mode = \"column-wise\"`: ",
            paste(ignored_args, collapse = ", "),
            ". Use `mode = \"overall\"` to forward them to `imputeLCMD::impute.MAR.MNAR()`.",
            call. = FALSE
        )
    }

    result <- impute_lcmd_columnwise(
        mat = as.matrix(data_to_impute),
        method.MNAR = cfg$method.MNAR,
        tune.sigma = cfg$tune.sigma,
        q = cfg$q,
        log_transform = cfg$log_transform,
        fallback_minprob = TRUE
    )

    imputed_df <- as.data.frame(result, check.names = FALSE)
    rownames(imputed_df) <- rownames(data_to_impute)
    colnames(imputed_df) <- target_cols

    return(imputed_df)
}

#' Whole-table LCMD imputation via imputeLCMD::impute.MAR.MNAR()
#'
#' The `mode = "overall"` engine behind [run_lcmd_imputation()]. Every missing
#' value is flagged as left-censored (MNAR) and the table is imputed in one
#' call on its original scale. This is the method used in version 1.3.1 and
#' earlier; keep the sequence of calls unchanged so results stay reproducible.
#'
#' @noRd
run_lcmd_overall <- function(data_to_impute, target_cols, control_LCMD = list()) {
    default_args <- list(
        method.MAR = "KNN",
        method.MNAR = "QRILC"
    )

    # Set all values as MNAR in the model selector
    model_selector <- imputeLCMD::model.Selector(data_to_impute)
    model_selector[[1]] <- rep(0, length(model_selector[[1]])) # 0 = MNAR

    imputation_args <- utils::modifyList(
        c(
            list(dataSet.mvs = as.matrix(data_to_impute), model.selector = model_selector),
            default_args
        ),
        control_LCMD
    )

    imputation_args <- filter_function_args(imputation_args, imputeLCMD::impute.MAR.MNAR)

    result <- try(
        do.call(imputeLCMD::impute.MAR.MNAR, imputation_args),
        silent = TRUE
    )

    if (inherits(result, "try-error")) {
        stop("LCMD imputation failed: ", conditionMessage(attr(result, "condition")))
    }

    imputed_df <- as.data.frame(result)
    rownames(imputed_df) <- rownames(data_to_impute)
    colnames(imputed_df) <- target_cols

    imputed_df
}

#' Standardized, sign-aligned, distance-weighted feature-wise KNN imputation
#' @noRd
impute_knn_scaled <- function(mat, k = 10L) {
    if (!is.numeric(k) || length(k) != 1L || is.na(k) || k < 1) {
        stop("`knn_k` must be a single positive integer.")
    }
    k <- as.integer(k)

    all_na_cols <- apply(mat, 2L, function(col) all(is.na(col)))
    if (any(all_na_cols)) {
        col_names <- colnames(mat)
        if (is.null(col_names)) col_names <- as.character(seq_len(ncol(mat)))
        stop(
            "KNN imputation failed: column(s) entirely missing: ",
            paste(col_names[all_na_cols], collapse = ", ")
        )
    }

    p <- ncol(mat)
    na_mask <- is.na(mat)
    if (!any(na_mask)) {
        return(mat)
    }

    mu <- colMeans(mat, na.rm = TRUE)
    sdv <- apply(mat, 2L, stats::sd, na.rm = TRUE)
    const_cols <- is.na(sdv) | sdv == 0
    sd_safe <- ifelse(const_cols, 1, sdv)

    Z <- sweep(sweep(mat, 2L, mu, "-"), 2L, sd_safe, "/")
    if (any(const_cols)) {
        Z[, const_cols] <- 0
    }

    Z_imp <- Z
    if (p == 1L) {
        Z_imp[na_mask] <- 0
    } else {
        R <- suppressWarnings(stats::cor(Z, use = "pairwise.complete.obs"))
        k_use <- min(k, p - 1L)

        na_cols <- which(colSums(na_mask) > 0L)
        for (j in na_cols) {
            miss_rows <- which(na_mask[, j])
            if (const_cols[j]) {
                Z_imp[miss_rows, j] <- 0
                next
            }

            rj <- R[j, ]
            sgn <- ifelse(is.na(rj) | rj >= 0, 1, -1)

            obs_j <- !na_mask[, j]
            Z_sub <- Z[obs_j, , drop = FALSE]
            diff_mat <- sweep(sweep(Z_sub, 2L, sgn, "*"), 1L, Z_sub[, j], "-")
            n_pair <- colSums(!is.na(diff_mat))
            d2 <- colMeans(diff_mat^2, na.rm = TRUE)
            d2[n_pair < 2L | seq_len(p) == j | const_cols | !is.finite(d2)] <- Inf

            for (i in miss_rows) {
                avail <- which(!na_mask[i, ] & is.finite(d2))
                if (length(avail) == 0L) {
                    Z_imp[i, j] <- 0
                } else {
                    ord <- avail[order(d2[avail])[seq_len(min(k_use, length(avail)))]]
                    w <- 1 / (d2[ord] + 1e-8)
                    Z_imp[i, j] <- sum(w * (sgn[ord] * Z[i, ord])) / sum(w)
                }
            }
        }
    }

    out <- sweep(sweep(Z_imp, 2L, sd_safe, "*"), 2L, mu, "+")
    out[!na_mask] <- mat[!na_mask]
    out
}
