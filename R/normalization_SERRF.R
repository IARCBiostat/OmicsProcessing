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

#' SERRF Normalization
#'
#' Applies the SERRF normalization method to remove unwanted variation (Fan 2019, Anal Chem).
#'
#' Reproducibility is decoupled from column ordering and thread count by deriving
#' an independent deterministic seed per \code{(feature, batch)} pair from
#' \code{seed} (while preserving the caller's global \code{.Random.seed}),
#' sorting selected predictors canonically, and passing \code{num.threads}
#' explicitly to both \code{ranger::ranger()} and \code{stats::predict()}.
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
#' @param seed Random number generator seed used to derive independent per-feature/batch seeds, default `0`. Set to `NULL` to avoid fixed seeding.
#' @param num_threads Positive integer number of CPU threads passed to `ranger::ranger()` and `predict()`. Default is `1L` to prevent oversubscription on shared HPC/SLURM systems.
#' @param scale_mode Character string specifying how SERRF drift predictions and
#'   batch-median alignments are applied: `"multiplicative"` (default; the
#'   original Fan et al. 2019 ratio formulation for strictly positive raw
#'   intensities) or `"additive"` (subtractive drift removal and additive
#'   batch-median alignment, recommended for `log1p`/`log2`-transformed or
#'   signed features where multiplicative ratios can distort values near zero
#'   or divide by zero).
#'
#' @return A normalized data frame.
#' @export
normalise_SERRF <- function(df,
                            target_cols = NULL,
                            is_qc = NULL,
                            strata_col = NULL,
                            num_screen_SERRF = 10,
                            seed = 0,
                            num_threads = 1L,
                            scale_mode = c("multiplicative", "additive")) {
    scale_mode <- match.arg(scale_mode)

    # Preserve caller global RNG state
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

    # ---- Initialization ----
    batch_levels <- levels(df[[strata_col]])
    df[["__is_qc"]] <- is_qc

    for (batch in batch_levels) {
        bm <- df[[strata_col]] == batch
        if (sum(bm & is_qc) < 2L || sum(bm & !is_qc) < 1L) {
            stop(
                "Each stratum must contain at least 2 QC samples and 1 non-QC sample (failed for stratum '",
                batch, "')."
            )
        }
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
            l <- min(num_screen_SERRF, length(other_cols))
            while (length(sel_names) < num_screen_SERRF && l <= length(other_cols)) {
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

    return(df_normalised)
}
