#' Hybrid Imputation: Random Forest + LCMD
#'
#' Performs hybrid imputation on selected target columns of a data frame by
#' combining Random Forest (RF) imputation via [run_rf_imputation()]
#' (`missForest`) and feature-wise left-censored missing data (LCMD) imputation
#' via [run_lcmd_imputation()]. Only non-QC rows are imputed. QC rows are
#' excluded from model fitting, OOB error estimation, and imputation, and are
#' returned unchanged. Non-target columns are also returned unchanged.
#'
#' For each target column, the final imputed values are selected according to
#' the scale-invariant per-feature out-of-bag normalised root mean squared error
#' (`NRMSE = sqrt(MSE / var_obs)`) from the RF model. Target columns with RF
#' NRMSE strictly below `oobe_threshold` (default `0.5`, corresponding to
#' out-of-bag \eqn{R^2 > 0.75}) use RF-imputed values, whereas target columns
#' with RF NRMSE greater than or equal to `oobe_threshold` (or `NA`) use
#' LCMD-imputed values. Because `oob` is normalised by observed feature
#' variance, the threshold is invariant to feature scale and units.
#'
#' In addition to the hybrid result, the function also returns the complete RF
#' and LCMD imputed data frames. This allows users to inspect feature-level
#' method choices, perform sensitivity analyses, compare alternative imputation
#' strategies, or generate new hybrid imputed data frames using different OOBE
#' thresholds without rerunning the imputation procedures.
#'
#' @param df A data frame with samples (rows) and features (columns).
#' @param target_cols Character vector of column names, or a single regular
#'   expression, identifying columns to impute. Only these columns are passed
#'   to the RF and LCMD imputation routines and only these columns can be
#'   modified in the returned data frames. Non-target columns are retained but
#'   are not imputed or used for method selection. If `NULL`, target columns are
#'   resolved automatically using `resolve_target_cols()`.
#' @param is_qc A logical vector (length `nrow(df)`, no `NA`s) indicating which
#'   rows are QC samples. Defaults to all `FALSE`.
#' @param method Imputation strategy to use (currently only \code{"RF-LCMD"} supported).
#' @param oobe_threshold Positive numeric scalar (default \code{0.5}, i.e.
#'   out-of-bag \eqn{R^2 > 0.75}). Features with RF NRMSE strictly below this
#'   threshold use RF; others use LCMD.
#' @param control_RF A named list of control arguments forwarded to
#'   \code{\link{run_rf_imputation}} (and \code{missForest::missForest()}),
#'   including internal \code{n_cores} (default \code{1L}).
#' @param control_LCMD A named list of control arguments forwarded to
#'   \code{\link{run_lcmd_imputation}}, supporting \code{method.MNAR}
#'   (\code{"QRILC"}, \code{"MinProb"}, or \code{"MinDet"}),
#'   \code{log_transform} (\code{"auto"}, \code{"always"}, or \code{"never"}),
#'   \code{tune.sigma}, and \code{q}.
#'
#' @return A named list with the following components:
#' \describe{
#'   \item{hybrid_rf_lcmd}{The fully imputed data frame combining RF and LCMD decisions (all rows retained; QC rows returned unchanged).}
#'   \item{rf}{The RF-imputed data frame in full row and column structure (non-QC rows imputed; QC rows returned unchanged).}
#'   \item{lcmd}{The LCMD-imputed data frame in full row and column structure (non-QC rows imputed; QC rows returned unchanged).}
#'   \item{oob}{A named numeric vector of scale-invariant per-feature out-of-bag NRMSE values from RF.}
#' }
#'
#' @seealso \code{\link{run_rf_imputation}}, \code{\link{run_lcmd_imputation}}
#'
#' @export
hybrid_imputation <- function(df,
                              target_cols = NULL,
                              is_qc = NULL,
                              method = c("RF-LCMD"),
                              oobe_threshold = 0.5,
                              control_RF = list(),
                              control_LCMD = list()) {
    method <- match.arg(method)

    if (is.null(is_qc)) {
        is_qc <- rep(FALSE, nrow(df))
    }
    if (!is.logical(is_qc) || length(is_qc) != nrow(df) || anyNA(is_qc)) {
        stop("`is_qc` must be a logical vector with length nrow(df) and no missing values.")
    }
    if (!is.numeric(oobe_threshold) || length(oobe_threshold) != 1L ||
        is.na(oobe_threshold) || !is.finite(oobe_threshold) || oobe_threshold <= 0) {
        stop("`oobe_threshold` must be a single positive finite numeric value.")
    }

    target_cols <- resolve_target_cols(df, target_cols)

    df_non_qc <- df[!is_qc, , drop = FALSE]

    # --- RF Imputation ---
    rf_result <- run_rf_imputation(df_non_qc, target_cols, control_RF)
    df_rf <- rf_result$imputed
    oob <- rf_result$oob

    # --- LCMD Imputation ---
    df_lcmd <- run_lcmd_imputation(df_non_qc, target_cols, control_LCMD)

    # --- Combine RF and LCMD based on OOBE (per-feature NRMSE) ---
    hybrid <- df_non_qc[, target_cols, drop = FALSE]

    for (feature in target_cols) {
        if (!is.na(oob[feature]) && oob[feature] < oobe_threshold) {
            hybrid[[feature]] <- df_rf[[feature]]
        } else {
            hybrid[[feature]] <- df_lcmd[[feature]]
        }
    }

    return(
        list(
            hybrid_rf_lcmd = {
                df_hybrid <- df
                df_hybrid[!is_qc, target_cols] <- hybrid
                df_hybrid
            },
            rf = {
                df_rf_all <- df
                df_rf_all[!is_qc, target_cols] <- df_rf
                df_rf_all
            },
            lcmd = {
                df_lcmd_all <- df
                df_lcmd_all[!is_qc, target_cols] <- df_lcmd
                df_lcmd_all
            },
            oob = oob
        )
    )
}
