test_that("hybrid_imputation validates is_qc and oobe_threshold and defaults oobe_threshold to 0.5", {
  expect_identical(formals(hybrid_imputation)$oobe_threshold, 0.5)

  df <- data.frame(a = c(1, NA, 3, 4, 5), b = c(2, 3, NA, 5, 6))

  expect_error(
    hybrid_imputation(df, c("a", "b"), is_qc = c(FALSE, NA, FALSE, FALSE, FALSE)),
    "is_qc"
  )
  expect_error(
    hybrid_imputation(df, c("a", "b"), is_qc = c("no", "yes", "no", "no", "no")),
    "is_qc"
  )
  expect_error(
    hybrid_imputation(df, c("a", "b"), is_qc = c(0, NA, 0, 0, 0)),
    "is_qc"
  )
  expect_error(
    hybrid_imputation(df, c("a", "b"), is_qc = c(TRUE, FALSE)),
    "is_qc"
  )
  expect_error(
    hybrid_imputation(df, c("a", "b"), oobe_threshold = -0.1),
    "oobe_threshold"
  )
})

test_that("hybrid_imputation retains QC rows unchanged and routes features scale-invariantly via NRMSE", {
  set.seed(42)
  n <- 60
  x <- rnorm(n, mean = 10, sd = 2)
  df <- data.frame(
    sample_id = paste0("S", seq_len(n)),
    f1 = x + rnorm(n, 0, 0.15),
    f2 = 2 * x + rnorm(n, 0, 0.15),
    f3 = -1.5 * x + rnorm(n, 0, 0.15),
    f4 = rnorm(n, mean = 5, sd = 1),
    stringsAsFactors = FALSE
  )
  is_qc <- seq_len(n) <= 4L
  df$f1[1] <- NA_real_    # QC row NA must stay NA
  df$f1[10:13] <- NA_real_
  df$f2[15:18] <- NA_real_
  df$f4[20:23] <- NA_real_

  set.seed(99)
  res1 <- suppressMessages(hybrid_imputation(
    df,
    target_cols = c("f1", "f2", "f3", "f4"),
    is_qc = is_qc,
    control_RF = list(ntree = 40, maxiter = 3, verbose = FALSE)
  ))

  expect_named(res1, c("hybrid_rf_lcmd", "rf", "lcmd", "oob"))
  expect_equal(nrow(res1$hybrid_rf_lcmd), n)
  expect_equal(nrow(res1$rf), n)
  expect_equal(nrow(res1$lcmd), n)

  # QC row NA remains untouched across all three outputs
  expect_true(is.na(res1$hybrid_rf_lcmd$f1[1]))
  expect_true(is.na(res1$rf$f1[1]))
  expect_true(is.na(res1$lcmd$f1[1]))

  # Non-QC NAs are imputed
  expect_false(anyNA(res1$hybrid_rf_lcmd[!is_qc, c("f1", "f2", "f3", "f4")]))

  # Well-predicted f1/f2 route to RF (NRMSE < 0.5); independent noise f4 routes to LCMD (NRMSE >= 0.5)
  expect_lt(res1$oob[["f1"]], 0.5)
  expect_lt(res1$oob[["f2"]], 0.5)
  expect_gte(res1$oob[["f4"]], 0.5)
  expect_identical(res1$hybrid_rf_lcmd$f1, res1$rf$f1)
  expect_identical(res1$hybrid_rf_lcmd$f4, res1$lcmd$f4)

  # Multiplying feature scale by 1e4 produces identical NRMSE routing decisions
  df_scaled <- df
  df_scaled[, c("f1", "f2", "f3", "f4")] <- df_scaled[, c("f1", "f2", "f3", "f4")] * 1e4
  set.seed(99)
  res2 <- suppressMessages(hybrid_imputation(
    df_scaled,
    target_cols = c("f1", "f2", "f3", "f4"),
    is_qc = is_qc,
    control_RF = list(ntree = 40, maxiter = 3, verbose = FALSE),
    control_LCMD = list(method.MNAR = "MinProb")
  ))
  expect_equal(res1$oob < 0.5, res2$oob < 0.5)
  expect_identical(res2$hybrid_rf_lcmd$f1, res2$rf$f1)
  expect_identical(res2$hybrid_rf_lcmd$f4, res2$lcmd$f4)
})

test_that("oob_metric = 'mse' routes on the raw out-of-bag MSE", {
  set.seed(42)
  n <- 60
  x <- rnorm(n, 10, 2)
  df <- data.frame(
    f1 = x + rnorm(n, 0, 0.15),
    f2 = 2 * x + rnorm(n, 0, 0.15),
    f3 = -1.5 * x + rnorm(n, 0, 0.15),
    f4 = rnorm(n, 5, 1)
  )
  df$f1[1:4] <- NA_real_
  df$f4[5:8] <- NA_real_
  ctrl <- list(ntree = 40, maxiter = 3, verbose = FALSE)

  set.seed(99)
  rf_only <- suppressMessages(run_rf_imputation(df, colnames(df), ctrl))

  # A threshold between the two raw MSE values sends f1 to RF and f4 to LCMD
  expect_lt(rf_only$oob_mse[["f1"]], rf_only$oob_mse[["f4"]])
  thr <- mean(rf_only$oob_mse[c("f1", "f4")])

  set.seed(99)
  res <- suppressMessages(hybrid_imputation(
    df,
    target_cols = colnames(df),
    oob_metric = "mse",
    oobe_threshold = thr,
    control_RF = ctrl
  ))
  expect_identical(res$oob, rf_only$oob_mse)
  expect_identical(res$hybrid_rf_lcmd$f1, res$rf$f1)
  expect_identical(res$hybrid_rf_lcmd$f4, res$lcmd$f4)

  expect_error(
    hybrid_imputation(df, colnames(df), oob_metric = "rmse"),
    "'arg' should be one of"
  )
})

test_that("hybrid_imputation forwards control_LCMD mode = 'overall'", {
  set.seed(42)
  n <- 60
  df <- data.frame(
    f1 = rnorm(n, 10, 2),
    f2 = rnorm(n, 5, 1),
    f3 = rnorm(n, 20, 3)
  )
  df$f1[df$f1 < stats::quantile(df$f1, 0.1)] <- NA_real_
  df$f2[1:5] <- NA_real_
  ctrl <- list(ntree = 20, maxiter = 2, verbose = FALSE)

  set.seed(5)
  res <- suppressMessages(hybrid_imputation(
    df,
    target_cols = colnames(df),
    control_RF = ctrl,
    control_LCMD = list(mode = "overall")
  ))

  # Same seed and same call order: RF first, then whole-table LCMD
  set.seed(5)
  invisible(suppressMessages(run_rf_imputation(df, colnames(df), ctrl)))
  expected_lcmd <- run_lcmd_imputation(df, colnames(df), list(mode = "overall"))
  expect_equal(unname(as.matrix(res$lcmd)), unname(as.matrix(expected_lcmd)))
})

test_that("hybrid_imputation accepts a numeric 0/1 is_qc like a logical one", {
  set.seed(42)
  n <- 40
  df <- data.frame(
    f1 = rnorm(n, 10, 2),
    f2 = rnorm(n, 5, 1),
    f3 = rnorm(n, 20, 3)
  )
  df$f1[1:4] <- NA_real_
  df$f2[6:8] <- NA_real_
  qc_logical <- rep(c(FALSE, TRUE), c(32, 8))
  ctrl <- list(ntree = 20, maxiter = 2, verbose = FALSE)

  set.seed(3)
  res_logical <- suppressMessages(hybrid_imputation(df, colnames(df), is_qc = qc_logical, control_RF = ctrl))
  set.seed(3)
  res_numeric <- suppressMessages(hybrid_imputation(df, colnames(df), is_qc = as.numeric(qc_logical), control_RF = ctrl))
  set.seed(3)
  res_integer <- suppressMessages(hybrid_imputation(df, colnames(df), is_qc = as.integer(qc_logical), control_RF = ctrl))

  expect_identical(res_numeric, res_logical)
  expect_identical(res_integer, res_logical)
  # QC rows are returned unchanged
  expect_identical(res_numeric$hybrid_rf_lcmd[qc_logical, ], df[qc_logical, ])
})
