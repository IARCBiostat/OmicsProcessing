test_that("Imputation works with missing values", {
  set.seed(1)
  df <- data.frame(
    A = c(1, 2, NA, 4),
    B = c(10, NA, 30, 40)
  )
  result <- run_lcmd_imputation(df, target_cols = c("A", "B"))
  expect_s3_class(result, "data.frame")
  expect_equal(dim(result), dim(df))
  expect_false(any(is.na(result)))
})

test_that("Fails if a target column is entirely NA", {
  df <- data.frame(
    A = c(NA_real_, NA_real_, NA_real_),
    B = c(1, 2, 3)
  )
  expect_error(
    run_lcmd_imputation(df, target_cols = c("A", "B")),
    "LCMD imputation failed"
  )
})

test_that("Fails if data frame has zero columns", {
  df <- data.frame(A = 1:5)
  expect_error(
    run_lcmd_imputation(df, target_cols = character(0)),
    "at least 1 column"
  )
})

test_that("Single column with missing data imputes successfully", {
  df <- data.frame(A = c(1, 2, NA, 4))
  result <- run_lcmd_imputation(df, target_cols = "A")
  expect_equal(ncol(result), 1)
  expect_false(any(is.na(result)))
})

# test_that("Fails if all values are NA", {
#   df <- data.frame(
#     A = c(NA, NA, NA),
#     B = c(1, 2, 3)
#   )
# #   expect_error(
#     run_lcmd_imputation(df, target_cols = c("A", "B"))
#     # "LCMD imputation failed"
# #   )
# })

# test_that("Non-numeric columns cause imputation failure", {
#   df <- data.frame(
#     A = c(1, NA, 3),
#     B = c("x", "y", "z")
#   )
#   expect_error(
#     run_lcmd_imputation(df, target_cols = c("A", "B")),
#     "LCMD imputation failed"
#   )
# })

test_that("Invalid imputation method triggers error", {
  df <- data.frame(A = c(1, NA, 3), B = c(4, NA, 6))
  expect_error(
    run_lcmd_imputation(df, c("A", "B"), control_LCMD = list(method.MAR = "InvalidMethod")),
    "LCMD imputation failed"
  )
})

test_that("Row names are preserved after imputation", {
  df <- data.frame(
    A = c(1, NA, 3),
    B = c(4, 5, NA),
    row.names = c("sample1", "sample2", "sample3")
  )
  result <- run_lcmd_imputation(df, target_cols = c("A", "B"))
  expect_equal(rownames(result), rownames(df))
})

test_that("LCMD imputes below-LOD raw right-skewed LC-MS data strictly positively and mostly below LOD", {
  set.seed(821)
  n_s <- 150
  n_f <- 30
  raw_lcms <- matrix(stats::rlnorm(n_s * n_f, meanlog = 10, sdlog = 1.5), nrow = n_s, ncol = n_f)
  lod <- apply(raw_lcms, 2, stats::quantile, probs = 0.15)
  raw_mvs <- raw_lcms
  for (j in seq_len(n_f)) raw_mvs[raw_mvs[, j] < lod[j], j] <- NA_real_
  colnames(raw_mvs) <- paste0("m", seq_len(n_f))
  rownames(raw_mvs) <- paste0("s", seq_len(n_s))
  df_raw <- as.data.frame(raw_mvs)
  na_mask <- is.na(raw_mvs)

  imp_proc <- impute_data(df_raw, imputation_method = "LCMD")
  imp_run <- run_lcmd_imputation(df_raw, target_cols = colnames(df_raw))

  vals_proc <- as.matrix(imp_proc)[na_mask]
  vals_run <- as.matrix(imp_run)[na_mask]

  # Strictly positive (0 negative imputed values) so downstream Log10 succeeds
  expect_true(all(vals_proc > 0))
  expect_true(all(vals_run > 0))

  # Majority of imputed values land below each feature's true LOD (not ~97% above!)
  above_lod_proc <- mean(vals_proc > lod[col(raw_mvs)[na_mask]])
  above_lod_run <- mean(vals_run > lod[col(raw_mvs)[na_mask]])
  expect_lt(above_lod_proc, 0.35)
  expect_lt(above_lod_run, 0.35)

  # Downstream Log10 transformation runs instead of skipping on negative values
  tr <- transform_data(imp_proc, "Log10")
  expect_identical(tr$transformation_method, "Log10")
  expect_false(anyNA(tr$df))
})

test_that("LCMD MinProb fallback stays strictly column-wise on multi-scale assays", {
  set.seed(211)
  n_mp <- 60
  X_mp <- cbind(
    matrix(stats::rnorm(n_mp * 5, mean = 5, sd = 1), nrow = n_mp, ncol = 5),
    matrix(stats::rnorm(n_mp * 5, mean = 1e5, sd = 2e4), nrow = n_mp, ncol = 5)
  )
  colnames(X_mp) <- c(sprintf("Small_%02d", 1:5), sprintf("Big_%02d", 1:5))
  rownames(X_mp) <- sprintf("S%02d", seq_len(n_mp))
  X_mp[1:5, "Small_01"] <- NA_real_
  # Constant column with 1 NA forces column-wise fallback without contaminating Small_01
  X_mp[, "Small_05"] <- 5.0
  X_mp[1, "Small_05"] <- NA_real_
  df_mp <- as.data.frame(X_mp)

  imp_proc <- impute_data(df_mp, imputation_method = "LCMD")
  expect_false(anyNA(imp_proc))
  expect_equal(imp_proc[1, "Small_05"], 5.0)
  expect_true(all(imp_proc[1:5, "Small_01"] > 0 & imp_proc[1:5, "Small_01"] < 15))

  imp_minprob <- run_lcmd_imputation(
    df_mp,
    target_cols = colnames(df_mp),
    control_LCMD = list(method.MNAR = "MinProb")
  )
  expect_false(anyNA(imp_minprob))
  expect_true(all(imp_minprob[1:5, "Small_01"] > 0 & imp_minprob[1:5, "Small_01"] < 15))
})

test_that("LCMD supports log-scale data with negative values and explicit log_transform modes", {
  set.seed(12)
  df_neg <- data.frame(
    A = c(stats::rnorm(40, mean = 0, sd = 1)),
    B = c(stats::rnorm(40, mean = -2, sd = 1))
  )
  df_neg$A[df_neg$A < stats::quantile(df_neg$A, 0.2)] <- NA_real_
  df_neg$B[df_neg$B < stats::quantile(df_neg$B, 0.2)] <- NA_real_

  res_auto <- impute_data(df_neg, imputation_method = "LCMD", lcmd_log_transform = "auto")
  expect_false(anyNA(res_auto))

  expect_error(
    run_lcmd_imputation(df_neg, c("A", "B"), control_LCMD = list(log_transform = "always")),
    "strictly positive"
  )
})

test_that("mode = 'overall' matches imputeLCMD::impute.MAR.MNAR() on the whole table", {
  set.seed(11)
  n <- 50
  df <- data.frame(
    A = stats::rnorm(n, mean = 10, sd = 2),
    B = stats::rnorm(n, mean = 20, sd = 3),
    C = stats::rnorm(n, mean = 5, sd = 1)
  )
  rownames(df) <- sprintf("S%02d", seq_len(n))
  df$A[df$A < stats::quantile(df$A, 0.15)] <- NA_real_
  df$B[df$B < stats::quantile(df$B, 0.10)] <- NA_real_

  set.seed(123)
  res <- run_lcmd_imputation(df, c("A", "B", "C"), control_LCMD = list(mode = "overall"))

  # Reference: the call made by version 1.3.1, every value flagged as MNAR
  set.seed(123)
  selector <- imputeLCMD::model.Selector(df)
  selector[[1]] <- rep(0, length(selector[[1]]))
  ref <- imputeLCMD::impute.MAR.MNAR(
    as.matrix(df),
    model.selector = selector,
    method.MAR = "KNN",
    method.MNAR = "QRILC"
  )

  expect_false(anyNA(res))
  expect_equal(unname(as.matrix(res)), unname(as.matrix(ref)))
  expect_equal(rownames(res), rownames(df))
  expect_equal(colnames(res), c("A", "B", "C"))
})

test_that("control_LCMD mode is validated and unused entries are reported", {
  set.seed(12)
  df <- data.frame(A = stats::rnorm(30, 10, 2), B = stats::rnorm(30, 20, 3))
  df$A[1:4] <- NA_real_

  expect_error(
    run_lcmd_imputation(df, c("A", "B"), control_LCMD = list(mode = "row-wise")),
    "invalid `mode`"
  )
  expect_warning(
    run_lcmd_imputation(df, c("A", "B"), control_LCMD = list(method.MAR = "KNN")),
    "no effect when `mode = \"column-wise\"`: method.MAR"
  )
  expect_no_warning(
    run_lcmd_imputation(df, c("A", "B"), control_LCMD = list(method.MNAR = "MinProb", q = 0.05))
  )
})
