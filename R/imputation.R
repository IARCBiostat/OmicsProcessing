#' Run Random Forest Imputation with Optional Parallelization
#'
#' This function performs missing value imputation using the \code{missForest} package
#' on a subset of columns in a data frame. Column selection can be explicit or based on a
#' regular expression, using \code{\link{resolve_target_cols}} internally.
#'
#' The function supports optional parallel execution via \code{missForest}'s \code{parallelize}
#' argument. If \code{n_cores} is less than or equal to 1, parallelization is disabled automatically
#' and the imputation runs sequentially.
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
#' @return A list with two components:
#' \describe{
#'   \item{imputed}{A data frame of the same shape as the input subset, with imputed values.}
#'   \item{oob}{A named numeric vector of scale-invariant per-feature out-of-bag
#'     normalised root mean squared errors (\code{NRMSE = sqrt(MSE / var_obs)})
#'     derived from \code{missForest}'s per-variable OOB MSE when
#'     \code{variablewise = TRUE}. Values of \code{0} indicate zero OOB error
#'     (or no missing values in that feature); \code{NA} indicates the OOB error
#'     could not be computed (e.g., zero-variance observed column).}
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

    list(imputed = rf_result$ximp, oob = feature_oob)
}

#' Run LCMD Imputation (Overall)
#'
#' Performs left-censored missing data (LCMD) imputation using
#' \code{imputeLCMD::impute.MAR.MNAR()} in overall mode.
#'
#' @param df A data frame containing the data to impute.
#' @param target_cols A character vector of column names to be imputed.
#' @param control_LCMD A named list of optional arguments:
#'   \describe{
#'     \item{\code{method.MAR}}{Method for MAR imputation (e.g., "KNN").}
#'     \item{\code{method.MNAR}}{Method for MNAR imputation (e.g., "QRILC", "MinProb").}
#'     Additional arguments accepted by \code{imputeLCMD::impute.MAR.MNAR()} may also be included.
#'   }
#'
#' @return A data frame of the same shape and order as the input, with imputed values.
#' @export
run_lcmd_imputation <- function(df, target_cols, control_LCMD = list()) {
    target_cols <- resolve_target_cols(df, target_cols)

    data_to_impute <- df[, target_cols, drop = FALSE]
    check_dataframe_validity(data_to_impute)
    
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

    return(imputed_df)
}
