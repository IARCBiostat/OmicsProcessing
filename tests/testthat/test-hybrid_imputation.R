test_that("hybrid_imputation validates is_qc and oobe_threshold and defaults oobe_threshold to 0.5", {
  expect_identical(formals(hybrid_imputation)$oobe_threshold, 0.5)

  df <- data.frame(a = c(1, NA, 3, 4, 5), b = c(2, 3, NA, 5, 6))

  expect_error(
    hybrid_imputation(df, c("a", "b"), is_qc = c(FALSE, NA, FALSE, FALSE, FALSE)),
    "is_qc"
  )
  expect_error(
    hybrid_imputation(df, c("a", "b"), is_qc = c(0, 1, 0, 0, 0)),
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
