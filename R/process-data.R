#' Process feature data
#'
#' This function processes feature data given specified metadata.
#' It supports exclusion of features with extreme missingness,
#' various imputation methods, transformation, plate correction, centering,
#' and case-control data handling.
#'
#' @param data A data frame with the first column as sample IDs and remaining columns containing feature values, where feature IDs are the column names.
#' @param data_meta_features Optional data frame containing metadata for the features, including information such as limit of detection and missingness percentage. Required for \code{imputation_method = "LOD"}; optional for \code{plate_correction = TRUE} (auto-built from feature column names in \code{data} when omitted).
#' @param data_meta_samples A data frame containing metadata for the samples, including information necessary for plate correction and case-control analysis.
#' @param col_samples A string specifying the column name in \code{data} that contains sample IDs (e.g., \code{"Idepic_Bio"}).
#' @param col_features A string specifying the column name in \code{data_meta_features} that contains feature IDs, which should match the column names of \code{data} (e.g., \code{"UNIPROT"}).
#' @param save A logical for whether you want to save the feature data, plots, and exclusion info. Default is \code{FALSE}.
#' @param path_out A string specifying the output directory where the processed data will be saved (created if it does not exist).
#' @param path_outliers A string specifying the output directory where outlier plots and exclusion info will be saved (defaults to \code{path_out} when \code{NULL}).
#' @param exclusion_extreme_feature A logical flag indicating whether to exclude features with extreme missingness. Default is \code{FALSE}.
#' @param missing_pct_feature A numeric value specifying the threshold percentage for missingness above which features will be excluded (e.g., \code{0.9}).
#' @param exclusion_extreme_sample A logical flag indicating whether to exclude samples with extreme missingness. Default is \code{FALSE}.
#' @param missing_pct_sample A numeric value specifying the threshold percentage for missingness above which samples will be excluded (e.g., \code{0.9}).
#' @param imputation A logical flag indicating whether imputation should be performed. Default is \code{FALSE}.
#' @param imputation_method A string specifying the method to use for imputation. Options include \code{"LOD"}, \code{"1/5th"}, \code{"KNN"}, \code{"PPCA"}, \code{"median"}, \code{"mean"}, \code{"RF"}, and \code{"LCMD"}.
#' @param col_LOD A string specifying the column name in \code{data_meta_features} that contains the limit of detection (LOD) values, required if \code{imputation_method} is \code{"LOD"}.
#' @param knn_k Positive integer number of nearest neighboring features forwarded to [impute_data()] when \code{imputation_method = "KNN"}. Default is \code{10L}.
#' @param lcmd_log_transform Character string (\code{"auto"}, \code{"always"}, or \code{"never"}) forwarded to [impute_data()] when \code{imputation_method = "LCMD"}. Default is \code{"auto"}.
#' @param rf_n_cores Positive integer number of CPU cores forwarded to [impute_data()] when \code{imputation_method = "RF"}. Default is \code{1L} (sequential execution).
#' @param transformation A logical flag indicating whether transformation should be performed. Default is \code{FALSE}.
#' @param transformation_method A string specifying the method to use for transformation. Options include \code{"InvRank"}, \code{"Log10"}, \code{"Log10Capped"}, and \code{"Log10ExclExtremes"}.
#'   The log-based methods are skipped, with a warning, if any value is zero or
#'   negative; the data then continues through the pipeline untransformed.
#' @param outlier A logical flag indicating whether outlier exclusion should be performed across features and samples. Default is \code{FALSE}.
#'   Detection is done by [outlier_pca_lof()], which from version 1.4.0 scales
#'   features to unit variance before PCA. The excluded samples can therefore
#'   differ from those excluded by version 1.3.1 or earlier; see the
#'   "Behaviour change" section of [outlier_pca_lof()].
#' @param scale_pca Logical; forwarded to [outlier_pca_lof()] when \code{outlier = TRUE}. Defaults to \code{TRUE} so features are scaled to unit variance before PCA. Set to \code{FALSE} for unscaled covariance PCA.
#' @param outlier_before_transformation Logical; if \code{TRUE} and both \code{outlier = TRUE} and \code{transformation = TRUE}, PCA + LOF outlier exclusion runs \emph{before} \code{transform_data()} so rank-based transformations such as \code{"InvRank"} do not compress extreme spikes before detection. Default is \code{FALSE} (runs after transformation).
#' @param plate_correction Logical; if \code{TRUE}, performs linear mixed-model
#'   plate/batch correction via [normalization_residualMixedModels()]. For each
#'   feature \code{Y}, fits \code{Y ~ fixed_to_keep + fixed_to_remove + (1 | random)}
#'   using \code{lme4::lmer()} (or \code{nlme::lme()} with \code{varIdent}
#'   weights when \code{col_HeteroSked} is supplied), and reconstructs the
#'   normalised values as the fitted contribution of \code{cols_listFixedToKeep}
#'   plus the model residuals -- removing random effects and unwanted fixed
#'   effects while retaining biological signal. Requires \code{data_meta_samples}
#'   containing all referenced covariates; when \code{data_meta_features} and
#'   \code{col_features} are supplied, only the feature ID column is used to
#'   match feature columns in \code{data} (other feature metadata columns are
#'   not used by the mixed model). Default is \code{FALSE}.
#' @param cols_listRandom Character string or vector specifying column(s) in
#'   \code{data_meta_samples} modelled as random intercepts and **removed**
#'   (e.g., technical grouping variables such as \code{"plate"}, \code{"batch"},
#'   or \code{"batch_plate"}).
#' @param cols_listFixedToKeep Character vector specifying column(s) in
#'   \code{data_meta_samples} modelled as fixed effects whose effects are
#'   **retained** in the normalised output (e.g., biological or study-design
#'   covariates such as \code{c("age", "center")} or \code{c("Center", "Country")}).
#' @param cols_listFixedToRemove Optional character vector specifying column(s)
#'   in \code{data_meta_samples} modelled as fixed effects and **removed**
#'   (e.g., nuisance covariates such as \code{"sex"} or \code{"fasting_status"}).
#'   Default is \code{NULL}.
#' @param col_HeteroSked Optional character scalar specifying a grouping column
#'   in \code{data_meta_samples} (which must also be included in
#'   \code{cols_listRandom}) for which group-specific residual variances are
#'   modelled via \code{nlme::lme()}. Default is \code{NULL}.
#' @param case_control A logical flag indicating whether the data are case-control and if matched samples should be handled accordingly. Default is \code{FALSE}.
#' @param col_case_control A string specifying the column name in \code{data_meta_samples} that contains matched case-control set IDs (e.g., \code{"Match_Caseset"}).
#' @param col_case_status Optional string specifying the column name in \code{data_meta_samples} containing case/control status (e.g., \code{"case_status"} or \code{"case_ctrl"}). When provided, a matched set is retained only if it contains at least one case and at least one control (supporting 1:1, 1:2, and 1:M matching while dropping degenerate 0-case or 0-control sets). Default is \code{NULL}.
#' @param centre_scale A logical flag indicating whether to center and scale the data. Default is \code{FALSE}.
#'
#' @return A list containing the processed feature data (\code{df_features}),
#'   filtered sample and feature metadata (\code{df_meta_samples},
#'   \code{df_meta_features}), and excluded IDs (\code{id_exclusions}). When
#'   \code{outlier = TRUE}, the list also includes the PCA + LOF pair plot
#'   (\code{plot_samples_outlier}) and the standalone PC1 vs PC2 scatter plot
#'   (\code{plot_samples_outlier_pc1_pc2}). When \code{save = TRUE}, outputs
#'   are additionally saved to \code{path_out} and \code{path_outliers}.
#'
#' @details
#' This function performs several data processing steps (in order):
#' \itemize{
#'   \item Excludes features with extreme missingness based on a specified threshold.
#'   \item Excludes samples with extreme missingness based on a specified threshold.
#'   \item Imputes missing values using various methods.
#'   \item Transforms the data using specified methods.
#'   \item Excludes outlying samples using PCA and LOF.
#'   \item Handles case-control data to ensure matched samples are treated appropriately.
#'   \item Corrects for plate effects using specified random and fixed effects.
#'   \item Centers and scales the data if \code{centre_scale} is \code{TRUE}.
#' }
#' @export

process_data <- function(
    data,
    data_meta_features = NULL,
    data_meta_samples = NULL,
    col_samples,
    col_features = NULL,
    save = FALSE,
    path_out = NULL,
    path_outliers = NULL,
    exclusion_extreme_feature = FALSE, missing_pct_feature = NULL,
    exclusion_extreme_sample = FALSE, missing_pct_sample = NULL,
    imputation = FALSE, imputation_method = NULL, col_LOD = NULL,
    knn_k = 10L, lcmd_log_transform = c("auto", "always", "never"), rf_n_cores = 1L,
    transformation = FALSE, transformation_method = NULL,
    outlier = FALSE, scale_pca = TRUE, outlier_before_transformation = FALSE,
    plate_correction = FALSE, cols_listRandom = NULL, cols_listFixedToKeep = NULL, cols_listFixedToRemove = NULL, col_HeteroSked = NULL,
    centre_scale = FALSE,
    case_control = FALSE, col_case_control = NULL, col_case_status = NULL) {
  if (!is.logical(scale_pca) || length(scale_pca) != 1L || is.na(scale_pca)) {
    stop("`scale_pca` must be a single non-missing logical value (TRUE or FALSE).")
  }
  if (!is.logical(outlier_before_transformation) || length(outlier_before_transformation) != 1L || is.na(outlier_before_transformation)) {
    stop("`outlier_before_transformation` must be a single non-missing logical value (TRUE or FALSE).")
  }
  # df and VAR checks ====
  ## Check if specified columns exist in the data frames
  OmicsProcessing::data_check(
    data = data,
    data_meta_features = data_meta_features,
    data_meta_samples = data_meta_samples,
    col_samples = col_samples,
    col_features = col_features,
    exclusion_extreme_feature = exclusion_extreme_feature,
    exclusion_extreme_sample = exclusion_extreme_sample,
    missing_pct_feature = missing_pct_feature,
    missing_pct_sample = missing_pct_sample
  )

  # make df ====
  df <- data %>%
    tibble::column_to_rownames(col_samples)
  df_meta_samples <- tibble::as_tibble(data_meta_samples)
  df_meta_features <- tibble::as_tibble(data_meta_features)

  # make labels ====
  labels <- OmicsProcessing::generate_labels(
    exclusion_extreme_feature = exclusion_extreme_feature,
    missing_pct_feature = missing_pct_feature,
    exclusion_extreme_sample = exclusion_extreme_sample,
    missing_pct_sample = missing_pct_sample,
    imputation = imputation,
    imputation_method = imputation_method,
    transformation = transformation,
    transformation_method = transformation_method,
    outlier = outlier,
    plate_correction = plate_correction,
    centre_scale = centre_scale
  )

  LABEL_exclusion_extreme_feature <- labels$LABEL_exclusion_extreme_feature
  LABEL_exclusion_extreme_sample <- labels$LABEL_exclusion_extreme_sample
  LABEL_imputation <- labels$LABEL_imputation
  LABEL_transformation <- labels$LABEL_transformation
  LABEL_outlier <- labels$LABEL_outlier
  LABEL_plate_correction <- labels$LABEL_plate_correction
  LABEL_centre_scale <- labels$LABEL_centre_scale

  # Extreme exclusion features ====
  if (exclusion_extreme_feature) {
    list_exclude_features <- OmicsProcessing::exclude_features(
      df = df,
      missing_pct_feature = missing_pct_feature
    )

    df <- list_exclude_features$df
    id_features_exclude <- list_exclude_features$id_features_exclude
  } else {
    id_features_exclude <- NULL
  }

  # Extreme exclusion samples ====
  if (exclusion_extreme_sample) {
    list_exclude_samples <- OmicsProcessing::exclude_samples(
      df = df,
      missing_pct_sample = missing_pct_sample
    )

    df <- list_exclude_samples$df
    id_samples_exclude <- list_exclude_samples$id_samples_exclude
  } else {
    id_samples_exclude <- NULL
  }

  # imputation ====
  if (imputation) {
    df <- OmicsProcessing::impute_data(
      df = df,
      df_meta_features = df_meta_features,
      imputation_method = imputation_method,
      col_LOD = col_LOD,
      col_features = col_features,
      knn_k = knn_k,
      lcmd_log_transform = lcmd_log_transform,
      rf_n_cores = rf_n_cores
    )
  }

  plot_samples_outlier <- NULL
  plot_samples_outlier_pc1_pc2 <- NULL
  id_samples_outlier <- NULL

  run_outlier_step <- function(df_in) {
    list_outliers <- OmicsProcessing::outlier_pca_lof(df = df_in, scale_pca = scale_pca)
    if (is.null(list_outliers$id_samples_outlier)) {
      LABEL_outlier <<- "FALSE"
    }
    plot_samples_outlier <<- list_outliers$plot_samples_outlier
    plot_samples_outlier_pc1_pc2 <<- list_outliers$plot_samples_outlier_pc1_pc2
    id_samples_outlier <<- list_outliers$id_samples_outlier
    list_outliers$df
  }

  # sample outlier exclusion (before transformation if requested) ====
  if (outlier && isTRUE(outlier_before_transformation)) {
    df <- run_outlier_step(df)
  }

  # transformation ====
  if (transformation) {
    list_transformation <- OmicsProcessing::transform_data(
      df = df,
      transformation_method = transformation_method
    )

    df <- list_transformation$df
    LABEL_transformation <- list_transformation$transformation_method
    LABEL_centre_scale <- list_transformation$centre_scale
  }

  # sample outlier exclusion (default: after transformation) ====
  if (outlier && !isTRUE(outlier_before_transformation)) {
    df <- run_outlier_step(df)
  }

  # case-control data ====
  if (case_control) {
    id <- c(id_samples_exclude, id_samples_outlier)
    df_meta_samples <- df_meta_samples %>%
      dplyr::filter(
        !(!!rlang::sym(col_samples) %in% id),
        !!rlang::sym(col_samples) %in% rownames(df)
      )

    list_casecontrol <- OmicsProcessing::filter_case_control(
      df = df,
      df_meta_samples = df_meta_samples,
      col_case_control = col_case_control,
      col_samples = col_samples,
      col_case_status = col_case_status
    )

    df <- list_casecontrol$df
    df_meta_samples <- list_casecontrol$df_meta_samples
    id_samples_casecontrol <- list_casecontrol$id_samples_casecontrol
  } else {
    id_samples_casecontrol <- NULL
  }

  # filter df_meta_samples/features if provided ====
  if (!is.null(df_meta_samples) && nrow(df_meta_samples) > 0 && !is.null(col_samples)) {
    id <- rownames(df)
    df_meta_samples <- df_meta_samples %>%
      dplyr::filter(!!rlang::sym(col_samples) %in% id)
  }

  if (!is.null(df_meta_features) && nrow(df_meta_features) > 0 && !is.null(col_features)) {
    id <- names(df)
    df_meta_features <- df_meta_features %>%
      dplyr::filter(!!rlang::sym(col_features) %in% id)
  }

  # plate correction ====
  if (plate_correction) {
    cat("# Plate correction \n")
    # Check required columns for plate correction
    if (is.null(cols_listRandom) || is.null(cols_listFixedToKeep)) {
      stop("* Both 'cols_listRandom' and 'cols_listFixedToKeep' must be provided for plate correction.")
    }
    if (is.null(data_meta_samples) || nrow(df_meta_samples) == 0) {
      stop("* 'data_meta_samples' must be provided for plate correction.")
    }

    # Auto-build minimal feature metadata from df columns if not provided
    if (is.null(data_meta_features) || is.null(col_features)) {
      meta_features_for_norm <- tibble::tibble(Name = colnames(df))
    } else {
      meta_features_for_norm <- df_meta_features %>%
        dplyr::rename(Name = tidyselect::all_of(col_features))
    }

    # make list for mixed model function
    list <- df %>%
      tibble::rownames_to_column(var = col_samples) %>%
      {
        list(
          data_features = .,
          data_samples = df_meta_samples,
          data_meta_features = meta_features_for_norm
        )
      }

    ## transformation
    df_normalised <- OmicsProcessing::normalization_residualMixedModels(
      list = list,
      identifier = col_samples, # sample ID
      listRandom = cols_listRandom, # variables to model as random effects; effects will be removed
      listFixedToKeep = cols_listFixedToKeep, # variables to model as fixed effects; effects will be kept
      listFixedToRemove = cols_listFixedToRemove, # variables to model as fixed effects; effects will be removed
      HeteroSked = col_HeteroSked
    ) # variable for which heteroscedasticity will be accounted for

    df <- df_normalised %>%
      tibble::column_to_rownames(col_samples)
  }

  # centre and scale ====
  if (centre_scale) {
    cat("# Centre and scale \n")
    num_cols <- vapply(df, is.numeric, logical(1))
    const_cols <- character(0)
    for (col_nm in names(df)[num_cols]) {
      x <- df[[col_nm]]
      s <- stats::sd(x, na.rm = TRUE)
      if (is.na(s) || s == 0) {
        const_cols <- c(const_cols, col_nm)
        df[[col_nm]] <- ifelse(is.na(x), NA_real_, 0)
      } else {
        df[[col_nm]] <- as.numeric(scale(x))
      }
    }
    if (length(const_cols) > 0L) {
      warning(
        "Constant (zero-SD) feature column(s) centered to 0 without scaling: ",
        paste(const_cols, collapse = ", "),
        call. = FALSE
      )
    }
    LABEL_centre_scale <- "TRUE"
    cat("## data centred and scaled \n")
  }

  # LABEL ====
  LABEL <- paste0(
    "exclusion-feature-", LABEL_exclusion_extreme_feature,
    "_exclusion-sample-", LABEL_exclusion_extreme_sample,
    "_imputation-", LABEL_imputation,
    "_transformation-", LABEL_transformation,
    "_outlier-", LABEL_outlier,
    "_platecorrection-", LABEL_plate_correction,
    "_centre-scale-", LABEL_centre_scale
  )

  # create id exclusions ====
  id_exclusions <- list(
    if (exists("id_features_exclude")) id_features_exclude else NULL,
    if (exists("id_samples_exclude")) id_samples_exclude else NULL,
    if (exists("id_samples_outlier")) id_samples_outlier else NULL,
    if (exists("id_samples_casecontrol")) id_samples_casecontrol else NULL
  )
  names(id_exclusions) <- c("id_features_exclude", "id_samples_exclude", "id_samples_outlier", "id_samples_casecontrol")

  cat("### total feature(s) excluded =", length(id_features_exclude), "\n")

  total_excluded_samples <- 0
  if (exists("id_samples_exclude")) {
    total_excluded_samples <- total_excluded_samples + length(id_samples_exclude)
  }
  if (exists("id_samples_outlier")) {
    total_excluded_samples <- total_excluded_samples + length(id_samples_outlier)
  }
  if (exists("id_samples_casecontrol")) {
    total_excluded_samples <- total_excluded_samples + length(id_samples_casecontrol)
  }
  cat("### total sample(s) excluded =", total_excluded_samples, "\n")

  # save ====
  if (save) {
    if (is.null(path_out) || !is.character(path_out) || length(path_out) != 1L || is.na(path_out) || !nzchar(path_out)) {
      stop("* 'path_out' must be a non-empty directory path when 'save = TRUE'.")
    }
    if (is.null(path_outliers)) {
      path_outliers <- path_out
    }
    if (!is.character(path_outliers) || length(path_outliers) != 1L || is.na(path_outliers) || !nzchar(path_outliers)) {
      stop("* 'path_outliers' must be NULL or a non-empty directory path when 'save = TRUE'.")
    }

    strip_trailing_sep <- function(p) {
      if (grepl("^[/\\\\]+$", p)) p else sub("[/\\\\]+$", "", p)
    }
    path_out_dir <- strip_trailing_sep(path_out)
    path_outliers_dir <- strip_trailing_sep(path_outliers)

    if (!dir.exists(path_out_dir)) {
      dir.create(path_out_dir, recursive = TRUE, showWarnings = FALSE)
    }
    if (!dir.exists(path_outliers_dir)) {
      dir.create(path_outliers_dir, recursive = TRUE, showWarnings = FALSE)
    }

    cat("# Saving to: ", path_out_dir, "\n")
    ## save outlier figure ====
    if (isTRUE(as.logical(LABEL_outlier))) {
      cat("## saving outlier plots \n")
      if (!is.null(plot_samples_outlier)) {
        grDevices::tiff(file.path(path_outliers_dir, paste0("plot-outliers_", LABEL, ".tiff")), width = 1200, height = 600, units = "px")
        tryCatch(print(plot_samples_outlier), finally = grDevices::dev.off())
      }
      if (!is.null(plot_samples_outlier_pc1_pc2)) {
        grDevices::tiff(file.path(path_outliers_dir, paste0("plot-outliers-pc1-pc2_", LABEL, ".tiff")), width = 800, height = 600, units = "px")
        tryCatch(print(plot_samples_outlier_pc1_pc2), finally = grDevices::dev.off())
      }
    }

    ## save excluded IDs ====
    cat("## saving exclusion info \n")
    save(id_exclusions, file = file.path(path_outliers_dir, paste0("id-exclusions_", LABEL, ".rda")))

    ## save feature data ====
    cat("## saving feature data \n")
    df_processed <- df %>%
      tibble::rownames_to_column(col_samples)
    save(df_processed, file = file.path(path_out_dir, paste0("data-features_", LABEL, ".rda")))
  }
  # return ====
  if (isTRUE(as.logical(LABEL_outlier))) {
    cat("# returning a list of data, outlier plots, and exclusion IDs")
    df <- df %>%
      tibble::rownames_to_column(col_samples)
    return(list(
      df_features = df,
      df_meta_samples = df_meta_samples,
      df_meta_features = df_meta_features,
      plot_samples_outlier = plot_samples_outlier,
      plot_samples_outlier_pc1_pc2 = plot_samples_outlier_pc1_pc2,
      id_exclusions = id_exclusions
    ))
  } else {
    cat("# returning a list of data and exclusion IDs")
    df <- df %>%
      tibble::rownames_to_column(col_samples)
    return(list(df_features = df, df_meta_samples = df_meta_samples, df_meta_features = df_meta_features, id_exclusions = id_exclusions))
  }
}

#' check required columns
#'
#' This function checks for the presence of required columns
#' It verifies that necessary columns are present based on specified exclusion flags.
#'
#' @param data Data frame containing sample data, which must include `col_samples`.
#' @param data_meta_features Optional data frame containing feature metadata, which must include
#'        `col_features` when `col_features` is supplied.
#' @param data_meta_samples Optional data frame containing sample metadata, which must include
#'        `col_samples` when provided.
#' @param col_samples Character vector specifying the column name(s) in `data` representing sample IDs.
#' @param col_features Character string specifying the column name in `data_meta_features` representing
#'        feature IDs (optional, only checked if provided).
#' @param exclusion_extreme_feature Logical; if `TRUE`, `missing_pct_feature`
#'        must be provided as a numeric threshold in `[0, 1]`.
#' @param exclusion_extreme_sample Logical; if `TRUE`, `missing_pct_sample`
#'        must be provided as a numeric threshold in `[0, 1]`.
#' @param missing_pct_feature Numeric value in `[0, 1]` indicating the acceptable proportion of missing data for features
#'        (required if `exclusion_extreme_feature` is `TRUE`).
#' @param missing_pct_sample Numeric value in `[0, 1]` indicating the acceptable proportion of missing data for samples
#'        (required if `exclusion_extreme_sample` is `TRUE`).
#'
#' @return Logical; `TRUE` if all checks pass, otherwise an error is raised.
#'
#' @export
data_check <- function(
    data,
    data_meta_features,
    data_meta_samples,
    col_samples,
    col_features = NULL,
    exclusion_extreme_feature = FALSE,
    exclusion_extreme_sample = FALSE,
    missing_pct_feature = NULL,
    missing_pct_sample = NULL) {
  # Check if required sample columns exist in data
  required_columns_data <- c(col_samples)
  if (!all(required_columns_data %in% colnames(data))) {
    stop("Sample ID column is missing.")
  }

  # Check if col_samples exists in data_meta_samples when provided
  if (!is.null(data_meta_samples) && !all(required_columns_data %in% colnames(data_meta_samples))) {
    stop("The specified 'col_samples' does not exist in 'data_meta_samples'.")
  }

  # Check if the col_features column exists in data_meta_features
  if (!is.null(col_features) && (is.null(data_meta_features) || !col_features %in% colnames(data_meta_features))) {
    stop("The specified 'col_features' does not exist in 'data_meta_features'.")
  }

  # Check numeric threshold for feature exclusions
  if (exclusion_extreme_feature) {
    if (is.null(missing_pct_feature) || !is.numeric(missing_pct_feature) ||
        length(missing_pct_feature) != 1L || is.na(missing_pct_feature) ||
        missing_pct_feature < 0 || missing_pct_feature > 1) {
      stop("'missing_pct_feature' must be a single numeric value in [0, 1] when 'exclusion_extreme_feature' is TRUE.")
    }
  }

  # Check numeric threshold for sample exclusions
  if (exclusion_extreme_sample) {
    if (is.null(missing_pct_sample) || !is.numeric(missing_pct_sample) ||
        length(missing_pct_sample) != 1L || is.na(missing_pct_sample) ||
        missing_pct_sample < 0 || missing_pct_sample > 1) {
      stop("'missing_pct_sample' must be a single numeric value in [0, 1] when 'exclusion_extreme_sample' is TRUE.")
    }
  }

  # If all checks pass, return TRUE to indicate success
  return(TRUE)
}

#' generate labels
#'
#' This function creates labels for saving based on several data processing options
#' (e.g., exclusion, imputation, transformation, outlier handling, etc.).
#' It returns a list of character labels that indicate the specified settings,
#' which can be used for file naming or tracking parameter choices.
#'
#' @param exclusion_extreme_feature Logical, whether extreme feature exclusion is applied.
#' @param missing_pct_feature Numeric, the percentage threshold for excluding features based on missing data (only used if `exclusion_extreme_feature` is TRUE).
#' @param exclusion_extreme_sample Logical, whether extreme sample exclusion is applied.
#' @param missing_pct_sample Numeric, the percentage threshold for excluding samples based on missing data (only used if `exclusion_extreme_sample` is TRUE).
#' @param imputation Logical, whether imputation is applied.
#' @param imputation_method Character, the method used for imputation (only used if `imputation` is TRUE).
#' @param transformation Logical, whether data transformation is applied.
#' @param transformation_method Character, the method used for transformation (only used if `transformation` is TRUE).
#' @param outlier Logical, whether outlier handling is applied.
#' @param plate_correction Logical, whether plate correction is applied.
#' @param centre_scale Logical, whether centering and scaling are applied.
#'
#' @return A list of character labels indicating the settings for each parameter.
#'
#' @export
generate_labels <- function(
    exclusion_extreme_feature,
    missing_pct_feature = NULL,
    exclusion_extreme_sample,
    missing_pct_sample = NULL,
    imputation,
    imputation_method = NULL,
    transformation,
    transformation_method = NULL,
    outlier,
    plate_correction,
    centre_scale) {
  # Create label for extreme feature exclusion
  LABEL_exclusion_extreme_feature <- if (exclusion_extreme_feature) {
    missing_pct_feature <- as.numeric(missing_pct_feature)
    as.character(missing_pct_feature)
  } else {
    "FALSE"
  }

  # Create label for extreme sample exclusion
  LABEL_exclusion_extreme_sample <- if (exclusion_extreme_sample) {
    missing_pct_sample <- as.numeric(missing_pct_sample)
    as.character(missing_pct_sample)
  } else {
    "FALSE"
  }

  # Create label for imputation method
  LABEL_imputation <- if (imputation) {
    as.character(imputation_method)
  } else {
    "FALSE"
  }

  # Create label for transformation method
  LABEL_transformation <- if (transformation) {
    as.character(transformation_method)
  } else {
    "FALSE"
  }

  # Create label for outlier handling
  LABEL_outlier <- if (outlier) "TRUE" else "FALSE"

  # Create label for plate correction
  LABEL_plate_correction <- if (plate_correction) "TRUE" else "FALSE"

  # Create label for centering and scaling
  LABEL_centre_scale <- if (centre_scale) "TRUE" else "FALSE"

  # Return labels as a list
  return(list(
    LABEL_exclusion_extreme_feature = LABEL_exclusion_extreme_feature,
    LABEL_exclusion_extreme_sample = LABEL_exclusion_extreme_sample,
    LABEL_imputation = LABEL_imputation,
    LABEL_transformation = LABEL_transformation,
    LABEL_outlier = LABEL_outlier,
    LABEL_plate_correction = LABEL_plate_correction,
    LABEL_centre_scale = LABEL_centre_scale
  ))
}

#' Exclude features with excessive missingness
#'
#' Excludes features (columns) from a feature data frame (`df`) whose
#' proportion of missing values exceeds `missing_pct_feature`.
#'
#' @param df A data frame of feature data only (samples in rows, features in columns).
#' @param missing_pct_feature Numeric threshold in `[0, 1]` for feature missingness exclusion (e.g., `0.2` for 20%).
#' @return A list containing:
#' \describe{
#'   \item{df}{The filtered data frame with excluded features removed.}
#'   \item{id_features_exclude}{A character vector of the names of features that were excluded.}
#' }
#'
#' @export
exclude_features <- function(
    df,
    missing_pct_feature = NULL) {
  if (is.null(missing_pct_feature) || !is.numeric(missing_pct_feature) ||
      length(missing_pct_feature) != 1L || is.na(missing_pct_feature) ||
      missing_pct_feature < 0 || missing_pct_feature > 1) {
    stop("'missing_pct_feature' must be a single numeric value in [0, 1].")
  }

  # Initialize the excluded features vector
  excluded_features <- character(0)

  VAR_missing_pct <- missing_pct_feature
  cat(paste0("# Exclusion features: excluding features with more than ", VAR_missing_pct * 100, "% missingness \n"))

  # Calculate missingness for each column
  missing_percentages <- colMeans(is.na(df))

  # Identify features to exclude based on missing data threshold
  excluded_features <- names(missing_percentages[missing_percentages > VAR_missing_pct])

  # Remove identified features from main data
  df <- df[, !(colnames(df) %in% excluded_features), drop = FALSE]

  # Report excluded features
  cat(paste0("## Exclusion features: excluded ", length(excluded_features), " feature(s) \n"))

  return(list(df = df, id_features_exclude = excluded_features))
}

#' Exclude samples with excessive missingness
#'
#' Excludes samples (rows) from a feature data frame (`df`) whose
#' proportion of missing values exceeds `missing_pct_sample`.
#'
#' @param df A data frame of feature data only (samples in rows with sample IDs as rownames, features in columns).
#' @param missing_pct_sample Numeric threshold in `[0, 1]` for sample missingness exclusion (e.g., `0.2` for 20%).
#'
#' @return A list containing:
#' \describe{
#'   \item{df}{The filtered data frame with excluded samples removed (preserving rownames).}
#'   \item{id_samples_exclude}{A character vector of the rownames of samples that were excluded.}
#' }
#'
#' @export
exclude_samples <- function(
    df,
    missing_pct_sample = NULL) {
  if (is.null(missing_pct_sample) || !is.numeric(missing_pct_sample) ||
      length(missing_pct_sample) != 1L || is.na(missing_pct_sample) ||
      missing_pct_sample < 0 || missing_pct_sample > 1) {
    stop("'missing_pct_sample' must be a single numeric value in [0, 1].")
  }

  # Initialize the excluded samples vector
  excluded_samples <- character(0)

  VAR_missing_pct <- missing_pct_sample
  cat(paste0("# Exclusion samples: excluding samples with more than ", VAR_missing_pct * 100, "% missingness \n"))

  # Calculate missingness for each row (sample)
  missing_percentages <- rowMeans(is.na(df))

  # Identify samples to exclude based on missing data threshold
  excluded_samples <- names(missing_percentages[missing_percentages > VAR_missing_pct])

  # Remove identified samples from main data while preserving data.frame class and rownames
  if (length(excluded_samples) > 0) {
    df <- df[!(rownames(df) %in% excluded_samples), , drop = FALSE]
  }

  # Report excluded samples
  cat(paste0("## Exclusion samples: excluded ", length(excluded_samples), " sample(s) \n"))

  return(list(df = df, id_samples_exclude = excluded_samples))
}

#' Impute missing data in a data frame
#'
#' This function imputes missing data in a data frame (`df`) using the specified
#' `imputation_method`. Supported methods include "LOD", "1/5th", "KNN", "PPCA", "median", "mean", "RF", and "LCMD".
#'
#' @param df A data frame with missing values to be imputed.
#' @param df_meta_features A data frame containing feature metadata, required for "LOD" imputation.
#' @param imputation_method A character string specifying the imputation method. Valid options are:
#'   "LOD", "1/5th", "KNN", "PPCA", "median", "mean", "RF", "LCMD".
#' @param col_LOD (Optional) Character name of the column in `df_meta_features` containing the limit of detection (LOD) values, required for "LOD" imputation.
#' @param col_features (Optional) Character name of the column in `df_meta_features` containing feature names, required for "LOD" imputation.
#' @param knn_k Positive integer number of nearest neighboring features for
#'   `imputation_method = "KNN"` (default `10L`). Features are standardized
#'   before distance calculation, sign-aligned so positively and negatively
#'   correlated neighbors both contribute, inverse-distance-squared weighted,
#'   and back-transformed to original units.
#' @param lcmd_log_transform Character string controlling log-space imputation for
#'   `imputation_method = "LCMD"`: `"auto"` (default; automatically applies
#'   `log()` / `exp()` for strictly positive right-skewed features or when raw
#'   QRILC would draw non-positive values), `"always"`, or `"never"`.
#' @param rf_n_cores Positive integer number of CPU cores for
#'   `imputation_method = "RF"` (default `1L`, sequential execution via
#'   [run_rf_imputation()]). Values `> 1L` enable variable-level parallelization
#'   with guaranteed `on.exit()` cluster cleanup.
#'
#' @return A data frame (`df`) with imputed values.
#'
#' @export
impute_data <- function(
    df,
    df_meta_features = NULL,
    imputation_method = "mean",
    col_features = NULL,
    col_LOD = NULL,
    knn_k = 10L,
    lcmd_log_transform = c("auto", "always", "never"),
    rf_n_cores = 1L) {
  # Define valid imputation methods
  valid_imputation_methods <- c("LOD", "1/5th", "KNN", "PPCA", "median", "mean", "RF", "LCMD")

  # Validate imputation method
  if (is.null(imputation_method) || !(imputation_method %in% valid_imputation_methods)) {
    stop(paste("* Invalid imputation method. Choose from:", paste(valid_imputation_methods, collapse = ", ")))
  }

  # Perform imputation based on selected method
  switch(imputation_method,
    "LOD" = {
      cat("## Imputation using LOD \n")
      # Check if required arguments are provided for LOD imputation
      if (is.null(df_meta_features) || is.null(col_features) || is.null(col_LOD)) {
        stop("* df_meta_features, col_features, and col_LOD parameters must be provided when using 'LOD' imputation method.")
      }
      data_LOD <- stats::setNames(df_meta_features[[col_LOD]], df_meta_features[[col_features]])
      replace_with_lod <- function(df, lod_vector) {
        for (col in names(lod_vector)) {
          if (col %in% names(df)) {
            df[[col]] <- ifelse(is.na(df[[col]]) | is.infinite(df[[col]]), lod_vector[[col]], df[[col]])
          }
        }
        return(df)
      }
      df <- df %>%
        replace_with_lod(data_LOD) %>%
        tibble::as_tibble() %>%
        tibble::add_column(id = rownames(df), .before = 1) %>%
        tibble::column_to_rownames(var = "id")
    },
    "1/5th" = {
      cat("## Imputation using 1/5th lowest detected value \n")
      num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
      all_na_cols <- num_cols[vapply(num_cols, function(nm) all(is.na(df[[nm]])), logical(1))]
      if (length(all_na_cols) > 0L) {
        warning(
          "`impute_data(imputation_method = '1/5th')` skipped entirely missing column(s): ",
          paste(all_na_cols, collapse = ", "),
          ".",
          call. = FALSE
        )
      }
      nonpos_cols <- setdiff(num_cols, all_na_cols)
      nonpos_cols <- nonpos_cols[vapply(
        nonpos_cols,
        function(nm) min(df[[nm]], na.rm = TRUE) <= 0,
        logical(1)
      )]
      if (length(nonpos_cols) > 0L) {
        warning(
          "`impute_data(imputation_method = '1/5th')` encountered non-positive values (<= 0) in column(s): ",
          paste(nonpos_cols, collapse = ", "),
          ". Consider `imputation_method = 'median'`, 'KNN', or 'LCMD' for signed or log-scale features.",
          call. = FALSE
        )
      }
      orig_rn <- rownames(df)
      df <- df %>%
        dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), function(x) {
          if (all(is.na(x))) {
            return(x)
          }
          ifelse(is.na(x), (1 / 5) * min(x, na.rm = TRUE), x)
        })) %>%
        as.data.frame(check.names = FALSE)
      rownames(df) <- orig_rn
    },
    "KNN" = {
      cat("## Imputation using standardized distance-weighted KNN \n")
      orig_rn <- rownames(df)
      imp_mat <- impute_knn_scaled(as.matrix(df), k = knn_k)
      df <- as.data.frame(imp_mat, check.names = FALSE)
      rownames(df) <- orig_rn
    },
    "PPCA" = {
      cat("## Imputation using probabilistic PCA \n")
      orig_rn <- rownames(df)
      n_pcs <- max(1L, min(3L, ncol(df) - 1L, nrow(df) - 1L))
      imp_mat <- df %>%
        as.matrix() %>%
        pcaMethods::pca(nPcs = n_pcs, method = "ppca", scale = "uv") %>%
        pcaMethods::completeObs()
      df <- as.data.frame(imp_mat, check.names = FALSE)
      rownames(df) <- orig_rn
    },
    "median" = {
      cat("## Imputation using median \n")
      df <- df %>%
        as.matrix() %>%
        missMethods::impute_median(type = "columnwise") %>%
        tibble::as_tibble() %>%
        tibble::add_column(id = rownames(df), .before = 1) %>%
        tibble::column_to_rownames(var = "id")
    },
    "mean" = {
      cat("## Imputation using mean \n")
      df <- df %>%
        as.matrix() %>%
        missMethods::impute_mean(type = "columnwise") %>%
        tibble::as_tibble() %>%
        tibble::add_column(id = rownames(df), .before = 1) %>%
        tibble::column_to_rownames(var = "id")
    },
    "RF" = {
      cat("## Imputation using random forest \n")
      if (!is.numeric(rf_n_cores) || length(rf_n_cores) != 1L || is.na(rf_n_cores) || rf_n_cores < 1) {
        stop("`rf_n_cores` must be a single positive integer (>= 1).")
      }
      orig_rn <- rownames(df)
      rf_n_cores_int <- as.integer(rf_n_cores)
      rf_res <- run_rf_imputation(
        df = df,
        target_cols = colnames(df),
        control_RF = list(
          parallelize = if (rf_n_cores_int > 1L) "variables" else "no",
          n_cores = rf_n_cores_int,
          verbose = TRUE
        )
      )
      df <- as.data.frame(rf_res$imputed, check.names = FALSE)
      rownames(df) <- orig_rn
    },
    "LCMD" = {
      cat("## Imputation using feature-wise LCMD (QRILC with column-wise MinProb fallback) \n")
      lcmd_log_transform <- match.arg(lcmd_log_transform)
      orig_rn <- rownames(df)
      imp_mat <- impute_lcmd_columnwise(
        mat = as.matrix(df),
        method.MNAR = "QRILC",
        tune.sigma = 0.3,
        q = 0.01,
        log_transform = lcmd_log_transform,
        fallback_minprob = TRUE
      )
      df <- as.data.frame(imp_mat, check.names = FALSE)
      rownames(df) <- orig_rn
    }
  )

  return(df)
}

#' Warn that a log transformation was skipped because of non-positive values
#'
#' @noRd
warn_transformation_skipped <- function(df, transformation_method) {
  df <- as.data.frame(df)
  bad <- names(df)[vapply(df, function(x) is.numeric(x) && any(x <= 0, na.rm = TRUE), logical(1))]
  preview <- if (length(bad) > 5L) {
    paste0(paste(bad[1:5], collapse = ", "), ", ...")
  } else {
    paste(bad, collapse = ", ")
  }
  warning(
    transformation_method, " transformation was requested but skipped: non-positive values (<= 0) ",
    "found in ", length(bad), " feature(s): ", preview,
    ". The data is returned untransformed.",
    call. = FALSE
  )
  invisible(NULL)
}

#' Apply Data Transformation to Data Frame
#'
#' @description This function applies various data transformations to a numeric data frame based on a specified transformation method.
#' Supported methods include "InvRank", "Log10", "Log10Capped", and "Log10ExclExtremes".
#'
#' @param df A data frame containing numeric data for transformation.
#' @param transformation_method A string specifying the transformation method to apply.
#' Supported values are "InvRank", "Log10", "Log10Capped", and "Log10ExclExtremes".
#'
#' @return A list containing:
#' \item{df}{The transformed data frame with the applied method.}
#' \item{transformation_method}{Character label of the applied transformation method, or \code{"FALSE"} if skipped.}
#' \item{centre_scale}{Character label (\code{"TRUE"} or \code{"FALSE"}) indicating whether the transformation centered and scaled the data.}
#' If conditions are not met for the specified transformation method, the original data frame will be returned in the list.
#'
#' @details
#' The log-based methods (\code{"Log10"}, \code{"Log10Capped"} and
#' \code{"Log10ExclExtremes"}) need strictly positive data. If any value is
#' zero or negative, the transformation is skipped for the whole data frame:
#' the data is returned unchanged and a warning names the affected features.
#' @export
transform_data <- function(
    df,
    transformation_method) {
  valid_transformation_methods <- c("InvRank", "Log10", "Log10Capped", "Log10ExclExtremes")

  # Validate transformation method ====
  if (is.null(transformation_method) || !(transformation_method %in% valid_transformation_methods)) {
    stop(paste("* Invalid transformation method. Choose from:", paste(valid_transformation_methods, collapse = ", ")))
  }

  # Define transformation functions based on method
  ## InvRank ====
  if (transformation_method == "InvRank") {
    cat("## Transformation using InvRank \n")
    fun_scale <- function(.x) {
      stats::qnorm((rank(.x, na.last = "keep") - 0.5) / sum(!is.na(.x))) # rank-inverse normalization
    }
    LABEL_transformation <- "InvRank"
    LABEL_centre_scale <- "FALSE"
  }
  ## Log10 ====
  else if (transformation_method == "Log10") {
    if (any(df <= 0, na.rm = TRUE)) {
      warn_transformation_skipped(df, "Log10")
      return(list(df = df, transformation_method = "FALSE", centre_scale = "FALSE"))
    } else {
      cat("## Transformation using Log10 \n")
      fun_scale <- function(.x) scale(log10(.x)) # log-transform and scale
      LABEL_transformation <- "Log10"
      LABEL_centre_scale <- "TRUE"
    }
  }
  ## Log10Capped ====
  else if (transformation_method == "Log10Capped") {
    if (any(df <= 0, na.rm = TRUE)) {
      warn_transformation_skipped(df, "Log10Capped")
      return(list(df = df, transformation_method = "FALSE", centre_scale = "FALSE"))
    } else {
      cat("## Transformation using Log10Capped \n")
      fun_scale <- function(.x) {
        out <- scale(log10(.x))
        pmin(pmax(out, -5), 5) # cap values to [-5, 5]
      }
      LABEL_transformation <- "Log10Capped"
      LABEL_centre_scale <- "TRUE"
    }
  }

  ## Log10ExclExtremes ====
  else if (transformation_method == "Log10ExclExtremes") {
    if (any(df <= 0, na.rm = TRUE)) {
      warn_transformation_skipped(df, "Log10ExclExtremes")
      return(list(df = df, transformation_method = "FALSE", centre_scale = "FALSE"))
    } else {
      cat("## Transformation using Log10ExclExtremes \n")
      fun_scale <- function(.x) {
        out <- scale(log10(.x))
        ifelse(abs(out) <= 5, out, NA) # exclude extremes outside [-5, 5]
      }
      LABEL_transformation <- "Log10ExclExtremes"
      LABEL_centre_scale <- "TRUE"
    }
  }

  # Apply transformation if function defined ====
  if (exists("fun_scale")) {
    df <- df %>%
      dplyr::mutate(dplyr::across(dplyr::where(is.numeric), fun_scale)) %>%
      dplyr::mutate(dplyr::across(dplyr::where(is.numeric), as.numeric))
  }

  return(list(df = df, transformation_method = LABEL_transformation, centre_scale = LABEL_centre_scale))
}

#' PCA-Based Outlier Detection Using LOF
#'
#' Performs Principal Component Analysis (PCA) on a data frame and identifies
#' sample outliers using the Local Outlier Factor (LOF) method. Optionally
#' returns a pair plot of up to the first 10 principal components and a
#' standalone PC1 vs PC2 scatter plot, both coloured by LOF with outliers
#' flagged by point shape (triangles). Samples detected as outliers are removed
#' from the returned data.
#'
#' @param df A numeric data frame with samples in rows and features in
#'           columns. Must not contain missing values. Other inputs, such as
#'           a matrix, are rejected with an error.
#' @param return_ggplot Logical; if `TRUE`, returns the PCA pair plot and
#'        standalone PC1 vs PC2 scatter plot highlighting outliers.
#' @param verbose Logical; if `TRUE`, prints progress messages.
#' @param scale_pca Logical; if `TRUE` (default), features are scaled to unit
#'        variance (`stats::prcomp(..., center = TRUE, scale. = TRUE)`) before
#'        PCA so high-intensity raw-scale features do not dominate the leading
#'        principal components. Any zero-variance (constant) columns are
#'        automatically dropped from PCA with a warning while being retained in
#'        the returned `df`. Set to `FALSE` only if features are already on a
#'        comparable variance scale and unscaled covariance PCA is explicitly
#'        desired.
#'
#' @details
#' `bigutilsr::LOF()` evaluates local density using neighbourhood sizes
#' `seq_k = c(4, 10, 30)` by default. When fewer than 31 samples are provided
#' (`5 <= nrow(df) <= 30`), `seq_k` is restricted dynamically to values
#' strictly smaller than `nrow(df)` so LOF does not fail with a
#' nearest-neighbour error. Inputs with fewer than 5 samples (or with zero
#' non-constant features when `scale_pca = TRUE`) cannot be scored with LOF and
#' are returned unchanged with a warning.
#'
#' @section Behaviour change:
#' From version 1.4.0, features are scaled to unit variance before PCA by
#' default (`scale_pca = TRUE`). Versions up to 1.3.1 ran PCA on centred but
#' unscaled data. The same input can therefore give a different set of
#' flagged outliers than it did under earlier versions. Set
#' `scale_pca = FALSE` to reproduce results from version 1.3.1 or earlier.
#'
#' @return A list with the following elements:
#' \describe{
#'   \item{df}{Filtered data frame with outliers removed. If missing values
#'             are present or detection is skipped, the original input is
#'             returned unchanged.}
#'   \item{plot_samples_outlier}{A `GGally::ggpairs` plot object showing PCA
#'                               pairs coloured by LOF with outliers flagged as
#'                               triangles, or `NULL` if `return_ggplot = FALSE`,
#'                               fewer than 2 PCs are available, or detection
#'                               was skipped.}
#'   \item{plot_samples_outlier_pc1_pc2}{A `ggplot2` scatter plot of PC1 vs PC2
#'                                       coloured by LOF with outliers flagged
#'                                       as triangles and labelled by sample ID,
#'                                       or `NULL` if `return_ggplot = FALSE`,
#'                                       fewer than 2 PCs are available, or
#'                                       detection was skipped.}
#'   \item{id_samples_outlier}{A character vector of sample IDs (rownames)
#'                             identified as outliers, or `NULL` if skipped due
#'                             to missing values.}
#' }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' result <- outlier_pca_lof(df = my_data)
#' head(result$df)
#' print(result$plot_samples_outlier)
#' print(result$plot_samples_outlier_pc1_pc2)
#' result$id_samples_outlier
#' }
outlier_pca_lof <- function(
    df,
    return_ggplot = TRUE,
    verbose = TRUE,
    scale_pca = TRUE) {
  if (!is.logical(scale_pca) || length(scale_pca) != 1L || is.na(scale_pca)) {
    stop("`scale_pca` must be a single non-missing logical value (TRUE or FALSE).")
  }
  if (!is.data.frame(df)) {
    stop("`df` must be a data frame.", call. = FALSE)
  }

  if (verbose) {
    cat("# Outlier exclusion using PCA and LOF \n")
  }

  # Check for missing values in the dataframe
  if (any(is.na(df))) {
    if (verbose) {
      cat("* There are missing values in the data; PCA is not possible with missing data\n")
      cat("* Outlier exclusions will be skipped and the label will be changed to reflect this\n")
    }
    # Return without outlier information if there are missing values
    return(list(
      df = df,
      plot_samples_outlier = NULL,
      plot_samples_outlier_pc1_pc2 = NULL,
      id_samples_outlier = NULL
    ))
  }

  if (nrow(df) < 5L) {
    warning(
      "Fewer than 5 samples supplied to `outlier_pca_lof()` (n = ", nrow(df),
      "); skipping PCA + LOF outlier detection.",
      call. = FALSE
    )
    return(list(
      df = df,
      plot_samples_outlier = NULL,
      plot_samples_outlier_pc1_pc2 = NULL,
      id_samples_outlier = character(0)
    ))
  }

  # All columns must be numeric for PCA
  check_dataframe_validity(df)

  df_pca <- df
  if (isTRUE(scale_pca)) {
    col_sds <- vapply(df_pca, stats::sd, numeric(1))
    const_cols <- !is.finite(col_sds) | col_sds == 0
    if (any(const_cols)) {
      dropped <- colnames(df_pca)[const_cols]
      preview <- if (length(dropped) > 5L) {
        paste0(paste(dropped[1:5], collapse = ", "), ", ... (", length(dropped), " total)")
      } else {
        paste(dropped, collapse = ", ")
      }
      warning(
        "Zero-variance (constant) feature(s) excluded before scaled PCA: ",
        preview,
        call. = FALSE
      )
      df_pca <- df_pca[, !const_cols, drop = FALSE]
    }
  }

  if (ncol(df_pca) == 0L) {
    warning(
      "No non-constant features available for PCA; skipping PCA + LOF outlier detection.",
      call. = FALSE
    )
    return(list(
      df = df,
      plot_samples_outlier = NULL,
      plot_samples_outlier_pc1_pc2 = NULL,
      id_samples_outlier = character(0)
    ))
  }

  # Step 1: PCA sample-wise
  n_rank <- min(10L, ncol(df_pca), nrow(df_pca))
  pca_samples <- stats::prcomp(x = df_pca, center = TRUE, scale. = scale_pca, rank. = n_rank)
  total_var <- sum(pca_samples$sdev^2)
  pca_var_pct <- if (total_var > 0) {
    round(100 * (pca_samples$sdev^2 / total_var), 1)
  } else {
    rep(0, length(pca_samples$sdev))
  }

  data_samples_analysis <- tibble::as_tibble(pca_samples$x) %>%
    tibble::add_column(id = rownames(df), .before = 1) %>%
    tibble::column_to_rownames(var = "id")

  # Step 2: Sample Outlier Detection (restrict seq_k strictly below nrow(df))
  seq_k <- c(4L, 10L, 30L)
  seq_k <- seq_k[seq_k < nrow(df)]
  llof_samples <- bigutilsr::LOF(data_samples_analysis, seq_k = seq_k)
  lof_thresh <- bigutilsr::tukey_mc_up(llof_samples) # Identify outlier threshold
  outliers_samples <- which(llof_samples > lof_thresh)
  id_samples_outlier <- rownames(data_samples_analysis)[outliers_samples]
  if (verbose) {
    cat(paste0("## Excluded ", length(id_samples_outlier), " sample(s)\n"))
  }

  # Step 3: Plots for sample outliers
  data_samples_analysis$llof <- llof_samples
  data_samples_analysis$outlier_status <- factor(
    ifelse(seq_len(nrow(data_samples_analysis)) %in% outliers_samples, "Outlier", "Inlier"),
    levels = c("Inlier", "Outlier")
  )
  data_samples_analysis$sample_label <- ifelse(
    data_samples_analysis$outlier_status == "Outlier",
    rownames(data_samples_analysis),
    ""
  )

  n_pcs <- min(10L, ncol(pca_samples$x))
  if (return_ggplot && n_pcs >= 2L) {
    if (verbose) {
      cat("## Creating sample outlier plots\n")
    }
    plot_samples_outlier <- GGally::ggpairs(
      data_samples_analysis,
      upper = list(continuous = "blank"),
      diag = list(continuous = "blankDiag"),
      lower = list(continuous = GGally::wrap("points", size = 1.8, alpha = 0.85)),
      columns = seq_len(n_pcs),
      mapping = ggplot2::aes(color = llof, shape = outlier_status),
      legend = c(2, 1)
    ) +
      ggplot2::scale_color_viridis_c(direction = -1, option = "F") +
      ggplot2::scale_shape_manual(
        name = NULL,
        values = c(Inlier = 16, Outlier = 17),
        breaks = "Outlier",
        labels = "Outlier"
      ) +
      ggplot2::guides(
        color = ggplot2::guide_colorbar(order = 1),
        shape = ggplot2::guide_legend(order = 2)
      ) +
      ggplot2::labs(
        color = paste0("Local outlier factor (thresh: ", round(lof_thresh, 2), ")"),
        title = paste0("PCA + LOF outlier detection - Samples to exclude: ", length(outliers_samples))
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        strip.background = ggplot2::element_rect(fill = "grey85", colour = NA),
        legend.position = "bottom",
        legend.box = "horizontal",
        panel.spacing = grid::unit(0.8, "lines")
      )

    plot_samples_outlier_pc1_pc2 <- ggplot2::ggplot(
      data_samples_analysis,
      ggplot2::aes(
        x = PC1,
        y = PC2,
        color = llof,
        shape = outlier_status
      )
    ) +
      ggplot2::geom_point(ggplot2::aes(size = outlier_status), alpha = 0.85) +
      ggplot2::scale_color_viridis_c(direction = -1, option = "F") +
      ggplot2::scale_shape_manual(
        name = NULL,
        values = c(Inlier = 16, Outlier = 17),
        breaks = "Outlier",
        labels = "Outlier"
      ) +
      ggplot2::scale_size_manual(values = c(Inlier = 2.2, Outlier = 3.8), guide = "none") +
      ggplot2::guides(
        color = ggplot2::guide_colorbar(order = 1),
        shape = ggplot2::guide_legend(order = 2, override.aes = list(size = 3.5))
      ) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.14)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.12)) +
      ggplot2::labs(
        x = paste0("PC1 (", pca_var_pct[1], "% variance)"),
        y = paste0("PC2 (", pca_var_pct[2], "% variance)"),
        color = paste0("LOF (thresh: ", round(lof_thresh, 2), ")"),
        title = paste0("PC1 vs PC2 - Samples to exclude: ", length(outliers_samples))
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        legend.position = "bottom",
        legend.box = "horizontal"
      )

    if (length(outliers_samples) > 0L) {
      outlier_rows <- data_samples_analysis[data_samples_analysis$outlier_status == "Outlier", , drop = FALSE]
      plot_samples_outlier_pc1_pc2 <- plot_samples_outlier_pc1_pc2 +
        ggplot2::geom_text(
          data = outlier_rows,
          ggplot2::aes(label = sample_label),
          vjust = -1.0,
          size = 3.5,
          fontface = "bold",
          show.legend = FALSE
        )
    }
  } else {
    plot_samples_outlier <- NULL
    plot_samples_outlier_pc1_pc2 <- NULL
  }

  # Step 4: Exclude Outliers
  if (length(outliers_samples) > 0) {
    df <- df[!rownames(df) %in% id_samples_outlier, , drop = FALSE] # Filter data
  }

  return(list(
    df = df,
    plot_samples_outlier = plot_samples_outlier,
    plot_samples_outlier_pc1_pc2 = plot_samples_outlier_pc1_pc2,
    id_samples_outlier = id_samples_outlier
  ))
}

#' Filter Samples Based on Case-Control Matched-Set Validity
#'
#' Filters samples in \code{df} and \code{df_meta_samples} to retain only valid
#' matched case-control sets among samples present in \code{df}. Rows with
#' \code{NA} in \code{col_case_control} are always excluded (never grouped into
#' a matched set).
#'
#' When \code{col_case_status} is supplied (recommended), a matched set is
#' retained if and only if it contains at least two distinct non-\code{NA}
#' status values (i.e., at least one case and at least one control), supporting
#' 1:1, 1:2, and general 1:M matched designs while dropping degenerate sets such
#' as 0-case/2-control sets left behind after outlier exclusion. When
#' \code{col_case_status} is \code{NULL}, sets with fewer than 2 samples are
#' dropped and sets of size \code{>= 2} are retained with a warning.
#'
#' @param df A data frame containing feature data where rows represent samples and columns represent features.
#' @param df_meta_samples A data frame containing sample metadata with at least the columns specified by \code{col_case_control} and \code{col_samples}.
#' @param col_case_control A string specifying the column name in \code{df_meta_samples} that contains matched case-control set IDs.
#' @param col_samples A string specifying the column name in \code{df_meta_samples} containing sample IDs matching \code{rownames(df)}.
#' @param col_case_status Optional string specifying the column name in \code{df_meta_samples} containing case/control status (e.g., \code{1}/\code{0} or \code{"case"}/\code{"control"}). Default is \code{NULL}.
#'
#' @return A list containing:
#' \describe{
#'   \item{df}{The filtered feature data frame (preserving rownames and 1-column data frame structure).}
#'   \item{df_meta_samples}{The filtered sample metadata data frame.}
#'   \item{id_samples_casecontrol}{Character vector of sample IDs excluded due to invalid or incomplete matched sets.}
#' }
#' @export
filter_case_control <- function(
    df,
    df_meta_samples,
    col_case_control,
    col_samples,
    col_case_status = NULL) {
  cat("# Filter for case control status \n")

  if (is.null(col_case_control) || !is.character(col_case_control) || length(col_case_control) != 1L) {
    stop("* The 'col_case_control' parameter must be provided as a single column name when 'case_control' is TRUE.")
  }
  if (!col_case_control %in% colnames(df_meta_samples)) {
    stop("* The specified 'col_case_control' does not exist in 'df_meta_samples'.")
  }
  if (is.null(col_samples) || !col_samples %in% colnames(df_meta_samples)) {
    stop("* The specified 'col_samples' does not exist in 'df_meta_samples'.")
  }
  if (!is.null(col_case_status)) {
    if (!is.character(col_case_status) || length(col_case_status) != 1L || !col_case_status %in% colnames(df_meta_samples)) {
      stop("* The specified 'col_case_status' does not exist in 'df_meta_samples'.")
    }
  }

  # Restrict metadata to samples actually present in df before checking matched sets
  meta_present <- df_meta_samples[df_meta_samples[[col_samples]] %in% rownames(df), , drop = FALSE]

  match_vals <- meta_present[[col_case_control]]
  has_valid_match_id <- !is.na(match_vals)

  if (!is.null(col_case_status)) {
    status_vals <- meta_present[[col_case_status]]
    eligible <- has_valid_match_id & !is.na(status_vals)
    meta_elig <- meta_present[eligible, , drop = FALSE]

    if (nrow(meta_elig) > 0L) {
      valid_sets <- meta_elig %>%
        dplyr::group_by(!!rlang::sym(col_case_control)) %>%
        dplyr::summarise(
          n_status = dplyr::n_distinct(!!rlang::sym(col_case_status)),
          .groups = "drop"
        ) %>%
        dplyr::filter(.data$n_status >= 2L) %>%
        dplyr::pull(!!rlang::sym(col_case_control))
      keep_mask <- eligible & (match_vals %in% valid_sets)
    } else {
      keep_mask <- rep(FALSE, nrow(meta_present))
    }
  } else {
    warning(
      "Without `col_case_status`, `filter_case_control()` drops NA matched sets and singletons (n < 2) ",
      "while retaining all sets with n >= 2. Supply `col_case_status` to also exclude degenerate sets ",
      "lacking at least one case and one control (e.g., 0-case/2-control sets).",
      call. = FALSE
    )
    meta_elig <- meta_present[has_valid_match_id, , drop = FALSE]
    if (nrow(meta_elig) > 0L) {
      valid_sets <- meta_elig %>%
        dplyr::group_by(!!rlang::sym(col_case_control)) %>%
        dplyr::summarise(n_members = dplyr::n(), .groups = "drop") %>%
        dplyr::filter(.data$n_members >= 2L) %>%
        dplyr::pull(!!rlang::sym(col_case_control))
      keep_mask <- has_valid_match_id & (match_vals %in% valid_sets)
    } else {
      keep_mask <- rep(FALSE, nrow(meta_present))
    }
  }

  id_keep <- meta_present[[col_samples]][keep_mask]
  id_exclusion_matchcaseset <- meta_present[[col_samples]][!keep_mask]

  cat("## Excluded", length(id_exclusion_matchcaseset), "samples due to already excluded or invalid matched caseset \n")

  df_meta_samples <- meta_present[keep_mask, , drop = FALSE]
  df <- df[rownames(df) %in% id_keep, , drop = FALSE]

  return(list(df = df, df_meta_samples = df_meta_samples, id_samples_casecontrol = id_exclusion_matchcaseset))
}
