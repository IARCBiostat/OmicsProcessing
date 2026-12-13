generate_test_df <- function(n = 40, na_frac = 0.1) {
  set.seed(123)

  # Generate strictly positive raw-scale values (appropriate for half-min)
  df <- data.frame(
    A = runif(n, min = 1, max = 5),
    B = runif(n, min = 1, max = 5),
    C = runif(n, min = 1, max = 5),
    D = runif(n, min = 1, max = 5),
    E = runif(n, min = 1, max = 5),
    F = runif(n, min = 1, max = 5),
    G = sample(letters, n, replace = TRUE) # non-numeric
  )
  rownames(df) <- paste0("sample_", seq_len(n))

  # Track NA positions for validation
  na_positions <- list()

  # Add missing values randomly in numeric columns
  na_count <- round(n * na_frac)
  for (col in c("A", "B", "C", "D", "E", "F")) {
    idx <- sample(seq_len(n), na_count)
    df[[col]][idx] <- NA
    na_positions[[col]] <- idx
  }

  return(list(
    df = df,
    na_positions = na_positions
  ))
}

test_that("remove_outliers works with explicit column names", {
  data <- generate_test_df(n = 40, na_frac = 0)
  df <- data$df # extract actual data frame

  is_qc <- rep(FALSE, nrow(df))
  is_qc[35:40] <- TRUE # 6 QC samples

  result <- remove_outliers(
    df,
    target_cols = c("A", "B", "C", "D"),
    is_qc = is_qc,
    method = "pca-lof-overall",
    impute_method = "half-min-value",
    restore_missing_values = TRUE
  )

  expect_s3_class(result$df_filtered, "data.frame")
  expect_true("plot_samples_outlier" %in% names(result))
  expect_true("excluded_ids" %in% names(result))
  expect_true(any(is_qc[rownames(result$df_filtered) %in% rownames(df)]))
})

test_that("remove_outliers works with regex column selection", {
  data <- generate_test_df(n = 40, na_frac = 0)
  df <- data$df # extract actual data frame

  names(df)[1:2] <- c("metab_1", "metab_2")
  is_qc <- rep(FALSE, nrow(df))
  is_qc[35:40] <- TRUE

  df[1, ] <- 25
  result <- remove_outliers(
    df,
    target_cols = "^metab_",
    is_qc = is_qc,
    method = "pca-lof-overall",
    impute_method = "half-min-value",
    restore_missing_values = FALSE
  )
  # print(result$df_filtered)
  expect_equal(ncol(result$df_filtered), ncol(df))
  expect_true(nrow(result$df_filtered) == (nrow(df) - 1))
})

test_that("remove_outliers works with all columns", {
  data <- generate_test_df(n = 40, na_frac = 0)
  df <- data$df[, -7] # extract actual data frame
  is_qc <- rep(FALSE, nrow(df))
  is_qc[35:40] <- TRUE

  df[1, ] <- 25
  df[5, ] <- 50
  result <- remove_outliers(
    df,
    target_cols = NULL,
    is_qc = is_qc,
    method = "pca-lof-overall",
    impute_method = "half-min-value",
    restore_missing_values = TRUE
  )

  expect_true(all(colnames(result$df_filtered) == colnames(df)))
  expect_true(nrow(result$df_filtered) < nrow(df))
})

test_that("remove_outliers works without is_qc argument", {
  data <- generate_test_df(n = 40, na_frac = 0.2)
  df <- data$df
  df[5, ] <- 25


  result <- remove_outliers(
    df = df,
    target_cols = c("A", "B"),
    method = "pca-lof-overall",
    impute_method = "half-min-value"
  )

  expect_true(nrow(result$df_filtered) == (nrow(df) - 1))
})

test_that("remove_outliers works without imputation", {
  data <- generate_test_df(n = 40, na_frac = 0)
  df <- data$df
  df[5, ] <- 25

  is_qc <- rep(FALSE, nrow(df))
  is_qc[35:40] <- TRUE

  result <- remove_outliers(
    df = df,
    target_cols = c("A", "B"),
    is_qc = is_qc,
    impute_method = NULL,
    method = "pca-lof-overall",
    restore_missing_values = FALSE
  )

  expect_true(nrow(result$df_filtered) < nrow(df))
})

test_that("remove_outliers restores missing values if requested", {
  data <- generate_test_df(n = 40, na_frac = 0.0)
  df <- data$df
  df[5, "A"] <- NA
  df[3, "B"] <- NA

  result <- remove_outliers(
    df = df,
    target_cols = c("A", "B"),
    method = "pca-lof-overall",
    impute_method = "half-min-value",
    restore_missing_values = TRUE
  )

  expect_true(is.na(result$df_filtered$A[5]))
  expect_true(is.na(result$df_filtered$B[3]))
})

test_that("remove_outliers restores missing values if requested + NAs in qc", {
  data <- generate_test_df(n = 40, na_frac = 0.0)
  df <- data$df
  df[5, "A"] <- NA
  df[3, "B"] <- NA
  df[37, "B"] <- NA

  is_qc <- rep(FALSE, nrow(df))
  is_qc[35:40] <- TRUE

  result <- remove_outliers(
    df = df,
    target_cols = c("A", "B"),
    is_qc = is_qc,
    method = "pca-lof-overall",
    impute_method = "half-min-value",
    restore_missing_values = TRUE
  )

  expect_true(is.na(result$df_filtered$A[5]))
  expect_true(is.na(result$df_filtered$B[3]))
  expect_true(is.na(result$df_filtered$B[37]))
})

test_that("remove_outliers throws error on invalid column", {
  data <- generate_test_df()
  df <- data$df

  expect_error(
    remove_outliers(df, target_cols = c("X", "Y"), is_qc = rep(FALSE, nrow(df))),
    "not in the dataframe"
  )
})

test_that("remove_outliers throws error if is_qc length is invalid", {
  data <- generate_test_df()
  df <- data$df

  expect_error(
    remove_outliers(df, target_cols = "A", is_qc = c(TRUE, FALSE)),
    "`is_qc` must be a logical vector"
  )
})

test_that("remove_outliers preserves original row order", {
  data <- generate_test_df()
  df <- data$df

  rownames(df) <- paste0("id_", seq_len(nrow(df)))

  result <- remove_outliers(
    df,
    target_cols = c("A", "B"),
    is_qc = rep(FALSE, nrow(df)),
    method = "pca-lof-overall",
    impute_method = "half-min-value"
  )

  expect_equal(rownames(result$df_filtered), rownames(df))
})


test_that("No stratification behaves like original", {
  set.seed(1)
  min_row_per_strata <- 40
  df <- data.frame(
    a = rnorm(min_row_per_strata),
    b = rnorm(min_row_per_strata),
    c = rnorm(min_row_per_strata),
    row.names = paste0("s", 1:min_row_per_strata)
  )
  res <- remove_outliers(
    df,
    target_cols = c("a", "b"),
    is_qc = rep(FALSE, nrow(df)),
    strata = NULL,
    impute_method = NULL,
    return_ggplots = FALSE
  )
  expect_true(is.list(res))
  expect_true(all(c("df_filtered", "excluded_ids") %in% names(res)))
  expect_true(nrow(res$df_filtered) <= nrow(df))
})

test_that("Stratification by column works and merges results", {
  set.seed(1)
  min_row_per_strata <- 40
  n_strata <- 3
  n_row <- min_row_per_strata * n_strata
  df <- data.frame(
    a = rnorm(n_row),
    b = rnorm(n_row),
    batch = rep(c("X", "Y", "Z"), each = min_row_per_strata),
    row.names = paste0("s", 1:n_row)
  )
  # mark a couple as QC (1 per batch)
  is_qc <- rep(FALSE, n_row)
  is_qc[c(1, 11, 21)] <- TRUE

  res <- remove_outliers(
    df,
    target_cols = c("a", "b"),
    is_qc = is_qc,
    strata = "batch",
    impute_method = "median",
    return_ggplots = FALSE
  )

  # QC should never be excluded
  expect_false(any(rownames(df)[is_qc] %in% res$excluded_ids))
  # Filtered df should still contain all QC rows
  expect_true(all(rownames(df)[is_qc] %in% rownames(res$df_filtered)))
})

test_that("Stratification by external vector works", {
  set.seed(1)
  min_row_per_strata <- 40
  n_strata <- 3
  n_row <- min_row_per_strata * n_strata
  df <- data.frame(
    a = rnorm(n_row),
    b = rnorm(n_row),
    row.names = paste0("s", 1:n_row)
  )
  grp <- rep(c("G1", "G2", "G3"), times = c(min_row_per_strata, min_row_per_strata, min_row_per_strata))
  res <- remove_outliers(
    df,
    target_cols = c("a", "b"),
    strata = grp,
    impute_method = NULL,
    return_ggplots = FALSE
  )
  expect_type(res$excluded_ids, "character")
  expect_true(nrow(res$df_filtered) <= nrow(df))
})

test_that("Non-target columns and NA restoration are handled consistently", {
  set.seed(1)
  min_row_per_strata <- 40
  n_strata <- 1
  n_row <- min_row_per_strata * n_strata
  df <- data.frame(
    a = c(rnorm(10), NA, rnorm(n_row - 11)), # include some NA
    b = rnorm(n_row),
    meta = letters[1:n_row],
    row.names = paste0("s", 1:n_row)
  )
  res <- remove_outliers(
    df,
    target_cols = c("a"),
    strata = NULL,
    impute_method = "median",
    restore_missing_values = TRUE
  )
  # meta should be preserved for retained rows
  expect_true("meta" %in% colnames(res$df_filtered))
  # NA restoration: any row kept should have original NA if it was NA pre-imputation
  kept <- rownames(res$df_filtered)
  expect_identical(
    is.na(res$df_filtered[kept, "a"]),
    is.na(df[kept, "a"])
  )
})

test_that("errors when imputation is off and missing present (lists cols + counts)", {
  set.seed(1)
  df <- data.frame(
    a = c(1, 2, NA, 4, 5),
    b = c(1, 2, 3, 4, 5)
  )
  rownames(df) <- paste0("s", seq_len(nrow(df)))

  err_msg <- NULL
  expect_error(
    {
      tryCatch(
        remove_outliers(
          df,
          target_cols = c("a", "b"),
          is_qc = rep(FALSE, nrow(df)),
          impute_method = NULL
        ),
        error = function(e) {
          err_msg <<- conditionMessage(e)
          stop(e)
        }
      )
    },
    # Only require a stable substring; newlines won't break this
    regexp = "Missing values detected in `target_cols` among non-QC rows"
  )

  # Now assert the detailed pieces on the captured message
  expect_match(err_msg, "Columns with missing values \\[n_missing\\]:\\s*a \\(1\\)\\.")
  expect_match(err_msg, 'impute_method = "half-min-value"')
})

test_that("global imputation kicks in when a stratum has all-NA column (warns with details)", {
  set.seed(2)
  df <- data.frame(
    a = c(1, 2, 3, NA, NA, NA),
    b = c(2, 3, 4, NA, NA, NA),
    batch = c("A", "A", "A", "B", "B", "B")
  )
  rownames(df) <- paste0("s", seq_len(nrow(df)))
  is_qc <- rep(FALSE, nrow(df))

  warn_msg <- NULL
  res <- withCallingHandlers(
    {
      remove_outliers(
        df,
        target_cols = c("a", "b"),
        strata = "batch",
        impute_method = "half-min-value",
        is_qc = is_qc,
        return_ggplots = FALSE
      )
    },
    warning = function(w) {
      warn_msg <<- conditionMessage(w)  # capture text
      # DO NOT muffle — let it propagate so default behavior remains
    }
  )

  # Assert that a warning occurred and contains the key parts
  expect_false(is.null(warn_msg))
  expect_match(warn_msg, "Applying temporary imputation on the whole non-QC dataset")
  expect_match(warn_msg, "Affected strata and columns:")

  # Light sanity checks on result
  expect_named(res, c("df_filtered", "plot_samples_outlier", "plot_samples_outlier_pc1_pc2", "excluded_ids"))
  expect_true(is.character(res$excluded_ids))
  expect_true(all(res$excluded_ids %in% rownames(df)))
  expect_true(all(rownames(res$df_filtered) %in% rownames(df)))
})


test_that("per-stratum path runs without triggering global imputation", {
  set.seed(3)
  df <- data.frame(
    a = c(1, NA, 3, 4, 5, 6),
    b = c(2, 3, NA, 5, 6, 7),
    batch = c("A", "A", "A", "B", "B", "B")
  )
  rownames(df) <- paste0("s", seq_len(nrow(df)))
  is_qc <- rep(FALSE, nrow(df))

  res <- remove_outliers(
    df,
    target_cols = c("a", "b"),
    strata = "batch",
    impute_method = "half-min-value",
    is_qc = is_qc
  )
  expect_true(is.list(res))
})

test_that("default impute_method is NULL and errors when NAs are present", {
  expect_null(formals(remove_outliers)$impute_method)

  set.seed(1)
  df <- data.frame(
    a = c(1, 2, NA, 4, 5),
    b = c(1, 2, 3, 4, 5)
  )
  rownames(df) <- paste0("s", seq_len(nrow(df)))

  expect_error(
    remove_outliers(df, target_cols = c("a", "b")),
    "Missing values detected in `target_cols` among non-QC rows"
  )
})

test_that("impute_with_half_min works across all numeric columns when cols is NULL", {
  df <- data.frame(
    a = c(2, NA, 6),
    b = c(NA, 10, 20),
    label = c("x", "y", "z"),
    stringsAsFactors = FALSE
  )

  out <- impute_with_half_min(df)
  expect_equal(out$a, c(2, 1, 6))
  expect_equal(out$b, c(5, 10, 20))
  expect_equal(out$label, c("x", "y", "z"))
})

test_that("remove_outliers rejects NA entries in is_qc and invalid scale_pca", {
  df <- data.frame(a = 1:10, b = 11:20, row.names = paste0("s", 1:10))
  is_qc <- rep(FALSE, 10)
  is_qc[3] <- NA

  expect_error(
    remove_outliers(df, target_cols = c("a", "b"), is_qc = is_qc),
    "no missing values"
  )
  expect_error(
    remove_outliers(df, target_cols = c("a", "b"), scale_pca = "yes"),
    "`scale_pca` must be a single non-missing logical value"
  )
})

test_that("remove_outliers supports impute_method = 'median' safely on negative/NPX-scale data", {
  set.seed(404)
  n <- 50
  df <- data.frame(
    npx1 = rnorm(n, mean = -3, sd = 0.8),
    npx2 = rnorm(n, mean = -2, sd = 0.8),
    npx3 = rnorm(n, mean = 0, sd = 0.8),
    npx4 = rnorm(n, mean = 2, sd = 0.8),
    row.names = sprintf("S_%02d", seq_len(n))
  )
  # Inject MAR NAs and a genuine outlier
  df$npx1[c(2, 3, 4)] <- NA
  df$npx2[c(5, 6)] <- NA
  df[1, ] <- df[1, ] + 12

  res <- expect_no_warning(
    remove_outliers(
      df,
      target_cols = paste0("npx", 1:4),
      impute_method = "median",
      restore_missing_values = TRUE
    )
  )
  expect_true("S_01" %in% res$excluded_ids)
  # Original NAs restored in retained rows
  expect_true(all(is.na(res$df_filtered[c("S_02", "S_03", "S_04"), "npx1"])))
  expect_true(all(is.na(res$df_filtered[c("S_05", "S_06"), "npx2"])))
})

test_that("remove_outliers forwards scale_pca and handles small strata (5 <= n <= 30)", {
  set.seed(505)
  n <- 30
  df <- data.frame(
    high1 = rnorm(n, 1e7, 2e6),
    high2 = rnorm(n, 1e7, 2e6),
    low1 = rnorm(n, 100, 10),
    low2 = rnorm(n, 100, 10),
    low3 = rnorm(n, 100, 10),
    low4 = rnorm(n, 100, 10),
    batch = rep(c("B1", "B2"), each = 15),
    row.names = sprintf("S_%02d", seq_len(n))
  )
  df[1, paste0("low", 1:4)] <- df[1, paste0("low", 1:4)] + 150

  res_scaled <- expect_no_error(
    remove_outliers(
      df,
      target_cols = c("high1", "high2", paste0("low", 1:4)),
      strata = "batch",
      scale_pca = TRUE
    )
  )
  res_unscaled <- expect_no_error(
    remove_outliers(
      df,
      target_cols = c("high1", "high2", paste0("low", 1:4)),
      strata = "batch",
      scale_pca = FALSE
    )
  )
  expect_true("S_01" %in% res_scaled$excluded_ids)
  expect_false("S_01" %in% res_unscaled$excluded_ids)
})

test_that("impute_with_half_min warns on negative values and skips all-NA columns safely", {
  df_neg <- data.frame(
    npx = c(-4.0, -2.0, NA, 1.5),
    zero_col = c(0.0, 2.0, NA, 5.0),
    pos_col = c(4.0, 8.0, NA, 12.0)
  )
  # Only the column with a negative minimum is reported; a zero minimum is not
  expect_warning(
    out <- impute_with_half_min(df_neg),
    "negative values in column\\(s\\): npx\\."
  )
  expect_equal(out$pos_col[3], 2.0)
  expect_equal(out$zero_col[3], 0)

  # A minimum of exactly zero produces no warning
  expect_no_warning(
    out_zero <- impute_with_half_min(df_neg, cols = c("zero_col", "pos_col"))
  )
  expect_equal(out_zero$zero_col[3], 0)

  # Unknown columns are rejected
  expect_error(
    impute_with_half_min(df_neg, cols = c("npx", "nope")),
    "Column\\(s\\) not found in `df`: nope"
  )

  # Positive-only subset produces no warning
  expect_no_warning(
    out_pos <- impute_with_half_min(df_neg, cols = "pos_col")
  )
  expect_equal(out_pos$pos_col[3], 2.0)

  # Entirely missing column emits warning and remains NA rather than Inf
  df_all_na <- data.frame(a = c(NA_real_, NA_real_), b = c(2, NA))
  expect_warning(
    out_na <- impute_with_half_min(df_all_na),
    "skipped entirely missing column\\(s\\): a"
  )
  expect_true(all(is.na(out_na$a)))
  expect_equal(out_na$b, c(2, 1))
})

test_that("remove_outliers warns once about negative values with stratified half-min imputation", {
  set.seed(42)
  n <- 60
  df <- data.frame(
    f1 = rnorm(n),
    f2 = rnorm(n),
    f3 = rnorm(n, mean = 100),
    batch = rep(c("A", "B", "C"), each = n / 3)
  )
  rownames(df) <- sprintf("S_%02d", seq_len(n))
  df$f1[c(2, 25, 45)] <- NA

  warnings_seen <- character()
  withCallingHandlers(
    remove_outliers(
      df,
      target_cols = c("f1", "f2", "f3"),
      strata = "batch",
      impute_method = "half-min-value"
    ),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  negative_warnings <- grep("negative values in column", warnings_seen, value = TRUE)
  expect_length(negative_warnings, 1L)
  expect_match(negative_warnings, "f1, f2\\.")
})
