#' Derive a deterministic 31-bit integer seed from a base seed and string keys
#' @noRd
serrf_derive_seed <- function(base_seed, ...) {
    key <- paste(c(as.character(base_seed), ...), collapse = "|")
    bytes <- utf8ToInt(key)
    mod <- 2147483647
    h <- 104729
    for (b in bytes) {
        h <- (h * 65599 + b) %% mod
    }
    as.integer(max(1, h))
}

#' Match `feature_group` to the target features
#'
#' Returns a character vector named by `target_cols` (`NA` = no group), or
#' `NULL` when no grouping is given. Warns when a named `feature_group` has no
#' entry for some target features, since those get no same-group exclusion.
#'
#' @noRd
resolve_serrf_feature_group <- function(feature_group, target_cols) {
    if (is.null(feature_group)) {
        return(NULL)
    }
    if (is.null(names(feature_group))) {
        if (length(feature_group) != length(target_cols)) {
            stop("`feature_group` must be named by `target_cols` or have length equal to `length(target_cols)`.")
        }
        return(stats::setNames(as.character(feature_group), target_cols))
    }

    not_covered <- setdiff(target_cols, names(feature_group))
    if (length(not_covered) > 0L) {
        preview <- if (length(not_covered) > 5L) {
            paste0(paste(not_covered[1:5], collapse = ", "), ", ...")
        } else {
            paste(not_covered, collapse = ", ")
        }
        warning(
            "`feature_group` has no entry for ", length(not_covered), " of ", length(target_cols),
            " target feature(s): ", preview, ". ",
            if (length(not_covered) == length(target_cols)) {
                "None of its names match `target_cols`, so no same-group exclusion is applied. "
            } else {
                "These features are treated as ungrouped, so no same-group exclusion is applied to them. "
            },
            "Check that the names of `feature_group` match the feature column names.",
            call. = FALSE
        )
    }
    stats::setNames(as.character(feature_group[target_cols]), target_cols)
}

#' SERRF Normalization
#'
#' Applies the SERRF (Systematic Error Removal using Random Forest)
#' normalization method to remove unwanted technical variation (Fan et al.,
#' 2019, \emph{Analytical Chemistry}, 91(5):3590--3596,
#' \url{https://doi.org/10.1021/acs.analchem.8b05592}).
#'
#' With a numeric \code{seed}, the result is repeatable and does not depend on
#' the order of the columns or on \code{num_threads}: each feature and batch
#' gets its own seed derived from \code{seed}, and the selected predictors are
#' sorted by name before fitting. See the section on seeds.
#'
#' @details
#' ## Sample size and stratum recommendations
#' Fan et al. (2019, \url{https://doi.org/10.1021/acs.analchem.8b05592})
#' designed SERRF for large-scale untargeted metabolomics studies (typically
#' \eqn{N \ge 500} total injections with frequent interspersed pooled QC
#' samples). Each stratum strictly requires at least 2 QC samples and 2 non-QC
#' study samples to compute Spearman screening correlations and fit random
#' forest models. In addition, \code{normalise_SERRF()} emits warnings when:
#' \itemize{
#'   \item any stratum has fewer than 8 QC samples or fewer than 5 non-QC study
#'     samples (underpowered per-batch screening and RF fitting), or
#'   \item the total dataset has fewer than 500 rows (\code{nrow(df) < 500}).
#' }
#' On smaller cohorts or batches, verify generalisation using held-out QC
#' cross-validation (e.g. \code{evaluate_serrf_cvrsd()}) rather than in-sample
#' QC RSD alone.
#'
#' ## Co-eluting degenerate-ion exclusion
#' On unclustered untargeted LC-MS peak tables, a compound's own \eqn{^{13}\mathrm{C}}
#' isotopes, adducts, and in-source fragments share nearly identical retention
#' times and correlate strongly (\eqn{r \ge 0.90}) in both QC and biological
#' study samples. Including a feature's own degenerate ions as SERRF predictors
#' can absorb genuine biological variation into the predicted drift. Supply
#' \code{feature_group} (e.g. from adduct/isotope grouping or retention-time
#' clustering) and/or \code{exclude_rt_window} (with \code{feature_rt} or
#' auto-parsed \code{"mass@rt"} feature names) to exclude co-eluting or
#' same-compound predictors when fitting each target feature.
#'
#' @param df A data frame or tibble.
#' @param target_cols Feature columns to normalize (character vector or selector passed to `resolve_target_cols`). At least 2 features are required.
#' @param is_qc Logical vector indicating which rows are QC samples. Must be the same length as the number of rows in `df` with no `NA` values.
#' @param strata_col Name of the column containing batch/strata IDs. If `NULL`, a dummy
#'   single-level strata is created so all samples are treated as one batch. When
#'   provided, the column must exist in `df` with no `NA` values.
#' @param num_screen_SERRF Number of correlated features to use in model fitting. Default is 10.
#'   Must be a single positive integer. If it exceeds the number of available predictor
#'   features (`length(target_cols) - 1`), it is capped to that number with a warning.
#' @param seed A single number (default `0`) from which a separate seed is
#'   derived for each feature and batch, or `NULL` to use the session's
#'   random-number stream. See the section on seeds.
#' @param num_threads Positive integer number of CPU threads passed to `ranger::ranger()` and `predict()`. Default is `1L` to prevent oversubscription on shared HPC/SLURM systems.
#' @param scale_mode Character string specifying how SERRF drift predictions and
#'   batch-median alignments are applied: `"multiplicative"` (default; the
#'   original Fan et al. 2019 ratio formulation for strictly positive raw
#'   intensities) or `"additive"` (subtractive drift removal and additive
#'   batch-median alignment, recommended for `log1p`/`log2`-transformed or
#'   signed features where multiplicative ratios can distort values near zero
#'   or divide by zero).
#' @param feature_group Optional vector (named by feature names in `target_cols`,
#'   or unnamed of length `length(target_cols)`) assigning features to
#'   compound/cluster groups. Predictors sharing the same non-`NA` group as the
#'   target feature are excluded from SERRF predictor screening to prevent
#'   degenerate-ion leakage.
#'   A named vector is matched by name. A target feature with no entry is
#'   treated as ungrouped, and a warning lists such features.
#' @param feature_rt Optional numeric vector of retention times (named by
#'   feature names in `target_cols`, or unnamed of length `length(target_cols)`).
#'   Used when `exclude_rt_window > 0`; if `NULL` and `exclude_rt_window > 0`,
#'   retention times are parsed automatically from `"mass@rt"` names via
#'   [parse_mass_rt()].
#' @param exclude_rt_window Non-negative numeric scalar (default `0`, disabled).
#'   When `> 0`, candidate predictors whose retention time falls within
#'   `+/- exclude_rt_window` of the target feature are excluded from SERRF
#'   predictor screening.
#' @param return_diagnostics Logical scalar (default `FALSE`). When `TRUE`,
#'   [evaluate_serrf_cvrsd()] is also run and its result is returned alongside
#'   the normalised data. This changes two things: the function returns a list
#'   instead of a data frame, and it takes about six times as long, because
#'   the normalisation is fitted five more times. See the section on
#'   diagnostics.
#'
#' @section Seeds and the random-number state:
#' \describe{
#'   \item{Numeric \code{seed} (default \code{0})}{The result is repeatable. The
#'     session's random-number state is the same after the call as before it,
#'     so later random steps in a script are not affected by this function.}
#'   \item{\code{seed = NULL}}{The function draws from the session's
#'     random-number stream and advances it. Repeated calls give different
#'     results; call \code{set.seed()} first to make one repeatable.}
#' }
#' Version 1.3.1 and earlier called \code{set.seed(seed)} and left the session
#' in that state, so a later unseeded step in the same script can now give
#' different numbers. For a given \code{seed}, the normalised values also
#' differ slightly from those of version 1.3.1 and earlier, by about as much
#' as choosing a different seed, because seeds are now set per feature and
#' batch.
#'
#' @references
#' Fan, S., Kind, T., Cajka, T., Hazen, S. L., Tang, W. H. W., Kaddurah-Daouk,
#' R., Irvin, M. R., Arnett, D. K., Barupal, D. K., & Fiehn, O. (2019).
#' Systematic Error Removal Using Random Forest for Normalizing Large-Scale
#' Untargeted Lipidomics Data. \emph{Analytical Chemistry}, 91(5), 3590--3596.
#' \url{https://doi.org/10.1021/acs.analchem.8b05592}
#'
#' @seealso \code{\link{evaluate_serrf_cvrsd}}
#'
#' @section Returning diagnostics:
#' With `return_diagnostics = TRUE` the return value is a list, not a data
#' frame, so code written for the default needs `$df_normalised`:
#' \preformatted{
#' out <- normalise_SERRF(df, ...)                             # a data frame
#' res <- normalise_SERRF(df, ..., return_diagnostics = TRUE)  # a list
#' out <- res$df_normalised                                    # the same data frame
#' res$diagnostics                                             # held-out QC evaluation
#' }
#' The diagnostics come from [evaluate_serrf_cvrsd()], which repeats the whole
#' normalisation once per fold (five by default) on subsets of the QC samples.
#' Expect roughly six times the run time of the default. To choose the number
#' of folds, or to evaluate without normalising again, call
#' [evaluate_serrf_cvrsd()] directly.
#'
#' @return With `return_diagnostics = FALSE` (default), the normalised data
#'   frame. With `return_diagnostics = TRUE`, a list with two elements:
#'   `df_normalised`, the same normalised data frame, and `diagnostics`, the
#'   output of [evaluate_serrf_cvrsd()].
#' @export
normalise_SERRF <- function(df,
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
                            return_diagnostics = FALSE) {
    scale_mode <- match.arg(scale_mode)
    if (!is.logical(return_diagnostics) || length(return_diagnostics) != 1L || is.na(return_diagnostics)) {
        stop("`return_diagnostics` must be a single non-missing logical value (TRUE or FALSE).")
    }

    # With a fixed seed, leave the caller's random-number state as it was on
    # entry. With `seed = NULL` the function draws from the caller's stream, so
    # the state must stay advanced or repeated calls would give the same draws.
    if (!is.null(seed)) {
        has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        if (has_seed) {
            old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        }
        on.exit({
            if (has_seed) {
                assign(".Random.seed", old_seed, envir = .GlobalEnv)
            } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                rm(".Random.seed", envir = .GlobalEnv)
            }
        }, add = TRUE)
    }

    # ---- Validation ----
    if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || !is.finite(seed))) {
        stop("`seed` must be NULL or a single finite numeric value.")
    }
    if (!is.numeric(num_threads) || length(num_threads) != 1L || is.na(num_threads) || !is.finite(num_threads) || num_threads < 1) {
        stop("`num_threads` must be a single positive integer.")
    }
    num_threads <- as.integer(num_threads)

    if (is.null(is_qc) || !is.logical(is_qc) || length(is_qc) != nrow(df) || anyNA(is_qc)) {
        stop("`is_qc` must be a non-NULL logical vector of length `nrow(df)` with no NA values.")
    }

    # Record original strata_col before potential temp-column aliasing for diagnostics
    orig_strata_col <- if (missing(strata_col) || is.null(strata_col) || !nzchar(strata_col)) NULL else strata_col
    temp_strata_cols <- character(0)

    if (missing(strata_col) || is.null(strata_col) || !nzchar(strata_col)) {
        strata_col <- "__serrf_strata"
        df[[strata_col]] <- factor("all_samples")
        temp_strata_cols <- c(temp_strata_cols, strata_col)
    } else {
        if (!is.character(strata_col) || length(strata_col) != 1L || is.na(strata_col)) {
            stop("`strata_col` must be NULL or a single column name.")
        }
        if (!strata_col %in% colnames(df)) {
            stop(paste0("Column '", strata_col, "' was not found in the input data frame."))
        }
        if (anyNA(df[[strata_col]])) {
            stop(paste0("Column '", strata_col, "' contains NA values; `strata_col` must have no NAs."))
        }

        if (!is.factor(df[[strata_col]])) {
            strata_col_factor <- paste0(strata_col, "_factor")
            df[[strata_col_factor]] <- as.factor(df[[strata_col]])
            strata_col <- strata_col_factor
            temp_strata_cols <- c(temp_strata_cols, strata_col_factor)
        }
    }

    target_cols <- resolve_target_cols(df, target_cols)

    na_in_features <- vapply(df[, target_cols, drop = FALSE], anyNA, logical(1))
    if (any(na_in_features)) {
        stop(paste0(
            "Some feature columns contain NA values:\n",
            paste(names(na_in_features)[na_in_features], collapse = ", "),
            "\nPlease impute or remove missing values before normalization."
        ))
    }

    non_numeric <- !vapply(df[, target_cols, drop = FALSE], is.numeric, logical(1))
    if (any(non_numeric)) {
        stop(
            "All selected feature columns must be numeric. Non-numeric columns: ",
            paste(target_cols[non_numeric], collapse = ", ")
        )
    }

    if (length(target_cols) < 2L) {
        stop("`normalise_SERRF()` requires at least 2 target features to fit predictor models.")
    }

    if (!is.numeric(num_screen_SERRF) || length(num_screen_SERRF) != 1L || is.na(num_screen_SERRF) || num_screen_SERRF < 1) {
        stop("`num_screen_SERRF` must be a single positive integer.")
    }
    num_screen_SERRF <- as.integer(num_screen_SERRF)
    max_predictors <- length(target_cols) - 1L
    if (num_screen_SERRF > max_predictors) {
        warning(
            "`num_screen_SERRF` (", num_screen_SERRF,
            ") exceeds the number of available predictor features (", max_predictors,
            "); capping to ", max_predictors, "."
        )
        num_screen_SERRF <- max_predictors
    }

    # Validate degenerate-ion exclusion arguments
    if (!is.numeric(exclude_rt_window) || length(exclude_rt_window) != 1L ||
        is.na(exclude_rt_window) || !is.finite(exclude_rt_window) || exclude_rt_window < 0) {
        stop("`exclude_rt_window` must be a single non-negative finite numeric value.")
    }

    grp_map <- resolve_serrf_feature_group(feature_group, target_cols)

    rt_map <- NULL
    if (exclude_rt_window > 0) {
        if (is.null(feature_rt)) {
            parsed_rt <- tryCatch(parse_mass_rt(target_cols, what = "rt"), error = function(e) NULL)
            if (is.null(parsed_rt) || anyNA(parsed_rt)) {
                stop(
                    "`exclude_rt_window > 0` requires `feature_rt` when `target_cols` are not valid 'mass@rt' names."
                )
            }
            rt_map <- stats::setNames(as.numeric(parsed_rt), target_cols)
        } else if (!is.null(names(feature_rt))) {
            if (!all(target_cols %in% names(feature_rt))) {
                stop("Named `feature_rt` must cover all `target_cols`.")
            }
            rt_vals <- as.numeric(feature_rt[target_cols])
            if (anyNA(rt_vals) || any(!is.finite(rt_vals))) {
                stop("`feature_rt` must contain finite numeric retention times for all `target_cols`.")
            }
            rt_map <- stats::setNames(rt_vals, target_cols)
        } else if (is.numeric(feature_rt) && length(feature_rt) == length(target_cols)) {
            if (anyNA(feature_rt) || any(!is.finite(feature_rt))) {
                stop("`feature_rt` must contain finite numeric retention times with no NAs.")
            }
            rt_map <- stats::setNames(as.numeric(feature_rt), target_cols)
        } else {
            stop("`feature_rt` must be a numeric vector named by `target_cols` or of length `length(target_cols)`.")
        }
    }

    # ---- Initialization ----
    batch_levels <- levels(df[[strata_col]])
    df[["__is_qc"]] <- is_qc

    underpowered_strata <- character(0)
    for (batch in batch_levels) {
        bm <- df[[strata_col]] == batch
        n_qc_b <- sum(bm & is_qc)
        n_s_b <- sum(bm & !is_qc)
        if (n_qc_b < 2L || n_s_b < 2L) {
            stop(
                "Each stratum must contain at least 2 QC samples and 2 non-QC samples (failed for stratum '",
                batch, "': n_qc = ", n_qc_b, ", n_sample = ", n_s_b, ")."
            )
        }
        if (n_qc_b < 8L || n_s_b < 5L) {
            underpowered_strata <- c(
                underpowered_strata,
                paste0(batch, " (n_qc = ", n_qc_b, ", n_sample = ", n_s_b, ")")
            )
        }
    }

    if (length(underpowered_strata) > 0L) {
        warning(
            "Underpowered stratum/strata detected in `normalise_SERRF()` (recommended: n_qc >= 8 and n_sample >= 5 per stratum): ",
            paste(underpowered_strata, collapse = "; "),
            ". Consider merging sparse strata or verifying held-out QC performance (Fan et al., 2019, https://doi.org/10.1021/acs.analchem.8b05592).",
            call. = FALSE
        )
    }

    if (nrow(df) < 500L) {
        warning(
            "`normalise_SERRF()` received N = ", nrow(df),
            " total rows (< 500). SERRF was developed for large-scale cohorts (N >= 500; Fan et al., 2019, ",
            "Anal. Chem. 91(5):3590-3596, https://doi.org/10.1021/acs.analchem.8b05592); on smaller cohorts ",
            "RF models may overfit pooled QCs. Verify generalisation with held-out QC cvRSD.",
            call. = FALSE
        )
    }

    qc_orig <- as.matrix(df[df[["__is_qc"]], target_cols, drop = FALSE])
    sample_orig <- as.matrix(df[!df[["__is_qc"]], target_cols, drop = FALSE])

    if (identical(scale_mode, "multiplicative")) {
        nonpos_feats <- target_cols[vapply(
            target_cols,
            function(nm) any(df[[nm]] <= 0),
            logical(1)
        )]
        if (length(nonpos_feats) > 0L) {
            preview <- if (length(nonpos_feats) > 5L) {
                paste0(paste(nonpos_feats[1:5], collapse = ", "), ", ... (", length(nonpos_feats), " total)")
            } else {
                paste(nonpos_feats, collapse = ", ")
            }
            warning(
                "`normalise_SERRF(..., scale_mode = 'multiplicative')` received non-positive values (<= 0) in feature(s): ",
                preview,
                ". Multiplicative SERRF ratios assume strictly positive raw intensities; ",
                "for log-transformed or signed features use `scale_mode = 'additive'`.",
                call. = FALSE
            )
        }
    }

    df_normalised <- df
    corrs_train <- list()
    corrs_target <- list()

    # ---- Precompute Correlations ----
    for (batch in batch_levels) {
        batch_mask <- df[[strata_col]] == batch
        train <- df[batch_mask & df[["__is_qc"]], target_cols, drop = FALSE] |> as.matrix()
        target <- df[batch_mask & !df[["__is_qc"]], target_cols, drop = FALSE] |> as.matrix()

        corrs_train[[batch]] <- suppressWarnings(stats::cor(train, method = "spearman"))
        corrs_target[[batch]] <- suppressWarnings(stats::cor(target, method = "spearman"))
    }

    n <- length(target_cols)
    step <- max(1L, floor(n / 10))

    scale_safe <- function(mat) {
        out <- scale(mat)
        out[!is.finite(out)] <- 0
        out
    }

    for (j in seq_along(target_cols)) {
        if (j %% step == 1L || j == n) {
            pct <- round(100 * j / n)
            cat(j, "out of", n, "features normalised (", pct, "%)\n")
        }
        feature_name <- target_cols[j]
        other_cols <- setdiff(target_cols, feature_name)
        if (!is.null(grp_map) && !is.na(grp_map[[feature_name]])) {
            same_grp <- names(grp_map)[!is.na(grp_map) & grp_map == grp_map[[feature_name]]]
            other_cols <- setdiff(other_cols, same_grp)
        }
        if (!is.null(rt_map) && exclude_rt_window > 0) {
            near_rt <- names(rt_map)[abs(rt_map - rt_map[[feature_name]]) <= exclude_rt_window]
            other_cols <- setdiff(other_cols, near_rt)
        }
        if (length(other_cols) == 0L) {
            warning(
                "No eligible predictor features remain for '", feature_name,
                "' after excluding same-group/co-eluting features; retaining original values.",
                call. = FALSE
            )
            next
        }
        k_screen <- min(num_screen_SERRF, length(other_cols))
        orig_all_pos <- all(df[[feature_name]] > 0)

        for (batch in batch_levels) {
            batch_mask <- df[[strata_col]] == batch
            batch_data <- df[batch_mask, target_cols, drop = FALSE] |> as.matrix()
            train_data <- df[batch_mask & df[["__is_qc"]], target_cols, drop = FALSE]
            target_data <- df[batch_mask & !df[["__is_qc"]], target_cols, drop = FALSE]
            qc_flags <- df[["__is_qc"]][batch_mask]

            # Deterministic, column-order-invariant predictor screening
            c_tr <- abs(corrs_train[[batch]][other_cols, feature_name])
            c_tg <- abs(corrs_target[[batch]][other_cols, feature_name])
            c_tr[is.na(c_tr)] <- -1
            c_tg[is.na(c_tg)] <- -1
            corr_train_order <- other_cols[order(-c_tr, other_cols)]
            corr_target_order <- other_cols[order(-c_tg, other_cols)]

            sel_names <- character(0)
            l <- k_screen
            while (length(sel_names) < k_screen && l <= length(other_cols)) {
                sel_names <- intersect(corr_train_order[seq_len(l)], corr_target_order[seq_len(l)])
                l <- l + 1L
            }
            sel_names <- sort(sel_names)

            y_train <- as.numeric(scale(train_data[[feature_name]], scale = FALSE))
            x_train <- scale_safe(as.matrix(train_data[, sel_names, drop = FALSE]))
            x_test <- scale_safe(as.matrix(target_data[, sel_names, drop = FALSE]))
            pred_colnames <- paste0("V", seq_along(sel_names))
            colnames(x_train) <- pred_colnames
            colnames(x_test) <- pred_colnames

            fit_seed <- if (is.null(seed)) NULL else serrf_derive_seed(seed, "fit", feature_name, batch)
            pred_seed <- if (is.null(seed)) NULL else serrf_derive_seed(seed, "pred", feature_name, batch)

            model <- ranger::ranger(
                y ~ .,
                data = data.frame(y = y_train, x_train),
                num.threads = num_threads,
                seed = fit_seed
            )
            pred_qc <- model$predictions
            pred_sample <- stats::predict(
                model,
                data = data.frame(x_test),
                num.threads = num_threads,
                seed = pred_seed
            )$predictions

            norm <- batch_data[, feature_name]
            qc_idx <- which(qc_flags)
            sample_idx <- which(!qc_flags)

            if (identical(scale_mode, "additive")) {
                norm[qc_idx] <- norm[qc_idx] - pred_qc
                norm[sample_idx] <- norm[sample_idx] - pred_sample

                med_qc_b <- stats::median(norm[qc_idx], na.rm = TRUE)
                med_qc_g <- stats::median(qc_orig[, feature_name], na.rm = TRUE)
                if (is.finite(med_qc_b) && is.finite(med_qc_g)) {
                    norm[qc_idx] <- norm[qc_idx] - (med_qc_b - med_qc_g)
                }

                med_s_b <- stats::median(norm[sample_idx], na.rm = TRUE)
                med_s_g <- stats::median(sample_orig[, feature_name], na.rm = TRUE)
                if (is.finite(med_s_b) && is.finite(med_s_g)) {
                    norm[sample_idx] <- norm[sample_idx] - (med_s_b - med_s_g)
                }
            } else {
                eps <- .Machine$double.eps * 100
                mean_qc_b <- mean(norm[qc_idx], na.rm = TRUE)
                if (is.finite(mean_qc_b) && abs(mean_qc_b) > eps) {
                    denom_qc <- (pred_qc + mean_qc_b) / mean_qc_b
                    safe_qc <- is.finite(denom_qc) & abs(denom_qc) > eps
                    norm[qc_idx[safe_qc]] <- norm[qc_idx[safe_qc]] / denom_qc[safe_qc]
                }

                mean_s_b <- mean(norm[sample_idx], na.rm = TRUE)
                if (is.finite(mean_s_b) && abs(mean_s_b) > eps) {
                    denom_s <- (pred_sample + mean_s_b) / mean_s_b
                    safe_s <- is.finite(denom_s) & abs(denom_s) > eps
                    norm[sample_idx[safe_s]] <- norm[sample_idx[safe_s]] / denom_s[safe_s]
                }

                med_qc_b <- stats::median(norm[qc_idx], na.rm = TRUE)
                med_qc_g <- stats::median(qc_orig[, feature_name], na.rm = TRUE)
                if (is.finite(med_qc_b) && is.finite(med_qc_g) && abs(med_qc_b) > eps && abs(med_qc_g) > eps) {
                    norm[qc_idx] <- norm[qc_idx] / (med_qc_b / med_qc_g)
                }

                med_s_b <- stats::median(norm[sample_idx], na.rm = TRUE)
                med_s_g <- stats::median(sample_orig[, feature_name], na.rm = TRUE)
                if (is.finite(med_s_b) && is.finite(med_s_g) && abs(med_s_b) > eps && abs(med_s_g) > eps) {
                    norm[sample_idx] <- norm[sample_idx] / (med_s_b / med_s_g)
                }
            }

            non_fin <- !is.finite(norm)
            if (any(non_fin)) {
                if (!is.null(seed)) {
                    set.seed(serrf_derive_seed(seed, "nonfin", feature_name, batch))
                }
                sd_fin <- stats::sd(norm[!non_fin], na.rm = TRUE)
                if (is.na(sd_fin)) sd_fin <- 0
                norm[non_fin] <- stats::rnorm(sum(non_fin), sd = sd_fin * 0.01)
            }
            df_normalised[batch_mask, feature_name] <- norm
        }

        # Clean final output (isolated per-feature seed; independent runif draws; no Inf on non-positive features)
        feat_values <- df_normalised[[feature_name]]
        feat_qc <- feat_values[is_qc]
        feat_sample <- feat_values[!is_qc]

        if (!is.null(seed)) {
            set.seed(serrf_derive_seed(seed, "clean", feature_name))
        }

        na_qc <- is.na(feat_qc)
        if (any(na_qc)) {
            sd_qc <- stats::sd(feat_qc, na.rm = TRUE)
            if (is.na(sd_qc)) sd_qc <- 0
            min_qc <- if (any(!na_qc)) min(feat_qc, na.rm = TRUE) else min(qc_orig[, feature_name], na.rm = TRUE)
            feat_qc[na_qc] <- stats::rnorm(sum(na_qc), mean = min_qc, sd = sd_qc * 0.1)
        }
        if (identical(scale_mode, "multiplicative") && orig_all_pos) {
            neg_qc <- !is.na(feat_qc) & feat_qc < 0
            if (any(neg_qc)) {
                pos_qc <- feat_qc[!is.na(feat_qc) & feat_qc > 0]
                min_pos_qc <- if (length(pos_qc) > 0L) min(pos_qc) else min(qc_orig[, feature_name], na.rm = TRUE)
                feat_qc[neg_qc] <- stats::runif(sum(neg_qc)) * min_pos_qc
            }
        }

        na_sample <- is.na(feat_sample)
        if (any(na_sample)) {
            sd_s <- stats::sd(feat_sample, na.rm = TRUE)
            if (is.na(sd_s)) sd_s <- 0
            min_s <- if (any(!na_sample)) min(feat_sample, na.rm = TRUE) else min(sample_orig[, feature_name], na.rm = TRUE)
            feat_sample[na_sample] <- stats::rnorm(sum(na_sample), mean = min_s, sd = sd_s * 0.1)
        }
        if (identical(scale_mode, "multiplicative") && orig_all_pos) {
            neg_sample <- !is.na(feat_sample) & feat_sample < 0
            if (any(neg_sample)) {
                pos_s <- feat_sample[!is.na(feat_sample) & feat_sample > 0]
                min_pos_s <- if (length(pos_s) > 0L) min(pos_s) else min(sample_orig[, feature_name], na.rm = TRUE)
                feat_sample[neg_sample] <- stats::runif(sum(neg_sample)) * min_pos_s
            }
        }

        df_normalised[[feature_name]][is_qc] <- feat_qc
        df_normalised[[feature_name]][!is_qc] <- feat_sample
    }

    drop_cols <- c("__is_qc", temp_strata_cols)
    df_normalised <- df_normalised[, !(names(df_normalised) %in% drop_cols), drop = FALSE]

    if (isTRUE(return_diagnostics)) {
        df_orig_clean <- df[, !(names(df) %in% drop_cols), drop = FALSE]
        diagnostics <- evaluate_serrf_cvrsd(
            df = df_orig_clean,
            target_cols = target_cols,
            is_qc = is_qc,
            strata_col = orig_strata_col,
            num_screen_SERRF = num_screen_SERRF,
            scale_mode = scale_mode,
            feature_group = grp_map, # already matched to target_cols above
            feature_rt = feature_rt,
            exclude_rt_window = exclude_rt_window,
            seed = seed,
            num_threads = num_threads
        )
        return(list(
            df_normalised = df_normalised,
            diagnostics = diagnostics
        ))
    }

    return(df_normalised)
}

#' Evaluate SERRF Normalisation with Held-Out QC Cross-Validation (cvRSD & D-ratio)
#'
#' Performs Monte Carlo cross-validation on pooled QC samples (default 5 folds,
#' 80% training QCs / 20% held-out validation QCs per stratum) to evaluate
#' out-of-sample SERRF normalisation quality without in-sample RF optimism
#' (Fan et al., 2019; Broadhurst et al., 2018).
#'
#' The whole normalisation is fitted once per fold, so the run time is about
#' `n_folds` times that of a single [normalise_SERRF()] call.
#'
#' In each fold, held-out QC injections are treated as non-QC targets
#' (`is_qc = FALSE`) during [normalise_SERRF()] fitting so the random forest
#' never sees them during training. Held-out QC dispersion (`cv_qc_rsd`, robust
#' `cv_qc_mad_rsd`, `cv_qc_sd`) and study-relative dispersion ratio
#' (`cv_d_ratio = SD_QC / SD_sample`) are compared against raw unnormalised
#' baselines.
#'
#' @param df A data frame or tibble.
#' @param target_cols Feature columns to evaluate (resolved via [resolve_target_cols()]).
#' @param is_qc Logical vector indicating QC rows (length `nrow(df)`, no `NA`s).
#'   Each stratum must contain at least 3 QC rows so at least 2 training QCs and
#'   1 held-out validation QC exist in every fold.
#' @param strata_col Optional column name in `df` containing batch/strata IDs.
#' @param num_screen_SERRF Number of correlated predictor features passed to [normalise_SERRF()].
#' @param scale_mode `"multiplicative"` (default) or `"additive"`, passed to [normalise_SERRF()].
#' @param feature_group Optional compound/cluster group vector passed to [normalise_SERRF()].
#' @param feature_rt Optional retention time vector passed to [normalise_SERRF()].
#' @param exclude_rt_window Non-negative retention time exclusion window passed to [normalise_SERRF()].
#' @param n_folds Positive integer number of Monte Carlo CV splits (default `5L`).
#' @param qc_train_frac Numeric fraction in `(0, 1)` of QC rows per stratum used
#'   for training in each fold (default `0.8`, i.e. 80%/20% split).
#' @param seed A single number (default `0`) for repeatable fold splits and
#'   SERRF fitting, which leaves the session's random-number state unchanged;
#'   or `NULL` to draw from and advance the session's stream, so that repeated
#'   calls differ.
#' @param num_threads Positive integer number of threads passed to [normalise_SERRF()] (default `1L`).
#'
#' @return A list with two data frames:
#' \describe{
#'   \item{per_feature}{Data frame with one row per feature and columns:
#'     `feature`, `raw_qc_rsd`, `cv_qc_rsd`, `raw_qc_mad_rsd`, `cv_qc_mad_rsd`,
#'     `raw_qc_sd`, `cv_qc_sd`, `raw_d_ratio`, `cv_d_ratio`.}
#'   \item{summary}{One-row data frame summarising cohort medians across all
#'     evaluated features (`median_raw_qc_rsd`, `median_cv_qc_rsd`,
#'     `median_raw_qc_sd`, `median_cv_qc_sd`, `median_raw_d_ratio`,
#'     `median_cv_d_ratio`, `n_folds`, `qc_train_frac`, `scale_mode`).}
#' }
#'
#' @references
#' Fan, S., Kind, T., Cajka, T., Hazen, S. L., Tang, W. H. W., Kaddurah-Daouk,
#' R., Irvin, M. R., Arnett, D. K., Barupal, D. K., & Fiehn, O. (2019).
#' Systematic Error Removal Using Random Forest for Normalizing Large-Scale
#' Untargeted Lipidomics Data. \emph{Analytical Chemistry}, 91(5), 3590--3596.
#' \url{https://doi.org/10.1021/acs.analchem.8b05592}
#'
#' Broadhurst, D., Goodacre, R., Reinke, S. N., Kuligowski, J., Wilson, I. D.,
#' Lewis, M. R., & Dunn, W. B. (2018). Guidelines and considerations for the use
#' of system suitability and quality control samples in mass spectrometry assays
#' applied in untargeted clinical metabolomic studies. \emph{Metabolomics},
#' 14(6), 72. \url{https://doi.org/10.1007/s11306-018-1367-3}
#'
#' @seealso \code{\link{normalise_SERRF}}
#' @export
evaluate_serrf_cvrsd <- function(df,
                                 target_cols = NULL,
                                 is_qc = NULL,
                                 strata_col = NULL,
                                 num_screen_SERRF = 10,
                                 scale_mode = c("multiplicative", "additive"),
                                 feature_group = NULL,
                                 feature_rt = NULL,
                                 exclude_rt_window = 0,
                                 n_folds = 5L,
                                 qc_train_frac = 0.8,
                                 seed = 0,
                                 num_threads = 1L) {
    scale_mode <- match.arg(scale_mode)

    # With a fixed seed, leave the caller's random-number state as it was on
    # entry. With `seed = NULL` the function draws from the caller's stream, so
    # the state must stay advanced or repeated calls would give the same draws.
    if (!is.null(seed)) {
        has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        if (has_seed) {
            old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        }
        on.exit({
            if (has_seed) {
                assign(".Random.seed", old_seed, envir = .GlobalEnv)
            } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                rm(".Random.seed", envir = .GlobalEnv)
            }
        }, add = TRUE)
    }

    if (!is.numeric(n_folds) || length(n_folds) != 1L || is.na(n_folds) || !is.finite(n_folds) || n_folds < 1) {
        stop("`n_folds` must be a single positive integer.")
    }
    n_folds <- as.integer(n_folds)

    if (!is.numeric(qc_train_frac) || length(qc_train_frac) != 1L || is.na(qc_train_frac) ||
        !is.finite(qc_train_frac) || qc_train_frac <= 0 || qc_train_frac >= 1) {
        stop("`qc_train_frac` must be a single numeric value strictly between 0 and 1.")
    }
    if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || !is.finite(seed))) {
        stop("`seed` must be NULL or a single finite numeric value.")
    }
    if (is.null(is_qc) || !is.logical(is_qc) || length(is_qc) != nrow(df) || anyNA(is_qc)) {
        stop("`is_qc` must be a non-NULL logical vector of length `nrow(df)` with no NA values.")
    }

    target_cols <- resolve_target_cols(df, target_cols)

    # Report unmatched group names once here; the per-fold calls suppress warnings
    feature_group <- resolve_serrf_feature_group(feature_group, target_cols)

    if (is.null(strata_col) || !nzchar(strata_col)) {
        strata_vec <- factor(rep("all_samples", nrow(df)))
    } else {
        if (!is.character(strata_col) || length(strata_col) != 1L || is.na(strata_col) || !strata_col %in% colnames(df)) {
            stop("`strata_col` must be NULL or a single column name present in `df`.")
        }
        if (anyNA(df[[strata_col]])) {
            stop("Column '", strata_col, "' contains NA values; `strata_col` must have no NAs.")
        }
        strata_vec <- as.factor(df[[strata_col]])
    }

    batch_levels <- levels(strata_vec)
    for (b in batch_levels) {
        bm <- strata_vec == b
        n_qc_b <- sum(bm & is_qc)
        n_s_b <- sum(bm & !is_qc)
        if (n_qc_b < 3L || n_s_b < 2L) {
            stop(
                "`evaluate_serrf_cvrsd()` requires at least 3 QC samples and 2 non-QC samples per stratum ",
                "(failed for stratum '", b, "': n_qc = ", n_qc_b, ", n_sample = ", n_s_b, ")."
            )
        }
    }

    eps <- .Machine$double.eps * 100
    safe_rsd <- function(x) {
        m <- mean(x, na.rm = TRUE)
        s <- stats::sd(x, na.rm = TRUE)
        if (!is.finite(m) || !is.finite(s) || abs(m) <= eps) NA_real_ else s / abs(m)
    }
    safe_mad_rsd <- function(x) {
        med <- stats::median(x, na.rm = TRUE)
        md <- stats::mad(x, na.rm = TRUE)
        if (!is.finite(med) || !is.finite(md) || abs(med) <= eps) NA_real_ else md / abs(med)
    }
    safe_dratio <- function(x_qc, x_s) {
        s_qc <- stats::sd(x_qc, na.rm = TRUE)
        s_s <- stats::sd(x_s, na.rm = TRUE)
        if (!is.finite(s_qc) || !is.finite(s_s) || s_s <= eps) NA_real_ else s_qc / s_s
    }

    n_feat <- length(target_cols)
    fold_rsd <- matrix(NA_real_, nrow = n_folds, ncol = n_feat)
    fold_mad_rsd <- matrix(NA_real_, nrow = n_folds, ncol = n_feat)
    fold_sd <- matrix(NA_real_, nrow = n_folds, ncol = n_feat)
    fold_dratio <- matrix(NA_real_, nrow = n_folds, ncol = n_feat)
    pooled_val_qc <- vector("list", n_folds)
    pooled_norm_s <- vector("list", n_folds)

    for (f in seq_len(n_folds)) {
        if (!is.null(seed)) {
            set.seed(serrf_derive_seed(seed, "cv_split", as.character(f)))
        }
        is_qc_fold <- rep(FALSE, nrow(df))
        val_qc_idx <- integer(0)

        for (b in batch_levels) {
            qc_b_idx <- which(strata_vec == b & is_qc)
            n_qc_b <- length(qc_b_idx)
            n_train <- max(2L, min(n_qc_b - 1L, as.integer(round(qc_train_frac * n_qc_b))))
            train_sel <- sample(qc_b_idx, size = n_train, replace = FALSE)
            val_sel <- setdiff(qc_b_idx, train_sel)
            is_qc_fold[train_sel] <- TRUE
            val_qc_idx <- c(val_qc_idx, val_sel)
        }

        fold_seed <- if (is.null(seed)) NULL else serrf_derive_seed(seed, "cv_fit", as.character(f))
        utils::capture.output(
            res_fold <- suppressWarnings(
                normalise_SERRF(
                    df = df,
                    target_cols = target_cols,
                    is_qc = is_qc_fold,
                    strata_col = strata_col,
                    num_screen_SERRF = num_screen_SERRF,
                    seed = fold_seed,
                    num_threads = num_threads,
                    scale_mode = scale_mode,
                    feature_group = feature_group,
                    feature_rt = feature_rt,
                    exclude_rt_window = exclude_rt_window,
                    return_diagnostics = FALSE
                )
            )
        )

        val_mat <- as.matrix(res_fold[val_qc_idx, target_cols, drop = FALSE])
        s_mat <- as.matrix(res_fold[!is_qc, target_cols, drop = FALSE])
        pooled_val_qc[[f]] <- val_mat
        pooled_norm_s[[f]] <- s_mat

        if (nrow(val_mat) >= 2L) {
            for (j in seq_len(n_feat)) {
                fold_rsd[f, j] <- safe_rsd(val_mat[, j])
                fold_mad_rsd[f, j] <- safe_mad_rsd(val_mat[, j])
                fold_sd[f, j] <- stats::sd(val_mat[, j], na.rm = TRUE)
                fold_dratio[f, j] <- safe_dratio(val_mat[, j], s_mat[, j])
            }
        }
    }

    raw_qc_mat <- as.matrix(df[is_qc, target_cols, drop = FALSE])
    raw_s_mat <- as.matrix(df[!is_qc, target_cols, drop = FALSE])

    raw_qc_rsd <- vapply(seq_len(n_feat), function(j) safe_rsd(raw_qc_mat[, j]), numeric(1))
    raw_qc_mad_rsd <- vapply(seq_len(n_feat), function(j) safe_mad_rsd(raw_qc_mat[, j]), numeric(1))
    raw_qc_sd <- vapply(seq_len(n_feat), function(j) stats::sd(raw_qc_mat[, j], na.rm = TRUE), numeric(1))
    raw_d_ratio <- vapply(seq_len(n_feat), function(j) safe_dratio(raw_qc_mat[, j], raw_s_mat[, j]), numeric(1))

    if (all(is.na(fold_sd))) {
        # Fallback for tiny single-stratum datasets where each fold holds out only 1 QC
        all_val <- do.call(rbind, pooled_val_qc)
        all_s <- do.call(rbind, pooled_norm_s)
        cv_qc_rsd <- vapply(seq_len(n_feat), function(j) safe_rsd(all_val[, j]), numeric(1))
        cv_qc_mad_rsd <- vapply(seq_len(n_feat), function(j) safe_mad_rsd(all_val[, j]), numeric(1))
        cv_qc_sd <- vapply(seq_len(n_feat), function(j) stats::sd(all_val[, j], na.rm = TRUE), numeric(1))
        cv_d_ratio <- vapply(seq_len(n_feat), function(j) safe_dratio(all_val[, j], all_s[, j]), numeric(1))
    } else {
        col_mean_safe <- function(m) {
            vapply(seq_len(ncol(m)), function(j) {
                v <- m[, j]
                if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
            }, numeric(1))
        }
        cv_qc_rsd <- col_mean_safe(fold_rsd)
        cv_qc_mad_rsd <- col_mean_safe(fold_mad_rsd)
        cv_qc_sd <- col_mean_safe(fold_sd)
        cv_d_ratio <- col_mean_safe(fold_dratio)
    }

    per_feature <- data.frame(
        feature = target_cols,
        raw_qc_rsd = raw_qc_rsd,
        cv_qc_rsd = cv_qc_rsd,
        raw_qc_mad_rsd = raw_qc_mad_rsd,
        cv_qc_mad_rsd = cv_qc_mad_rsd,
        raw_qc_sd = raw_qc_sd,
        cv_qc_sd = cv_qc_sd,
        raw_d_ratio = raw_d_ratio,
        cv_d_ratio = cv_d_ratio,
        stringsAsFactors = FALSE
    )

    med_safe <- function(x) if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE)
    summary_df <- data.frame(
        median_raw_qc_rsd = med_safe(raw_qc_rsd),
        median_cv_qc_rsd = med_safe(cv_qc_rsd),
        median_raw_qc_sd = med_safe(raw_qc_sd),
        median_cv_qc_sd = med_safe(cv_qc_sd),
        median_raw_d_ratio = med_safe(raw_d_ratio),
        median_cv_d_ratio = med_safe(cv_d_ratio),
        n_folds = n_folds,
        qc_train_frac = qc_train_frac,
        scale_mode = scale_mode,
        stringsAsFactors = FALSE
    )

    list(
        per_feature = per_feature,
        summary = summary_df
    )
}
