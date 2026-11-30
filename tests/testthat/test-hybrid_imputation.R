test_that("hybrid_imputation validates is_qc type, length, and NAs", {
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
})

test_that("hybrid_imputation retains QC rows unchanged in hybrid_rf_lcmd, rf, and lcmd", {
  set.seed(42)
  n <- 30
  x <- rnorm(n, mean = 10, sd = 2)
  df <- data.frame(
    sample_id = paste0("S", seq_len(n)),
    f1 = x + rnorm(n, 0, 0.1),
    f2 = 2 * x + rnorm(n, 0, 0.1),
    f3 = rnorm(n, mean = 5, sd = 1),
    stringsAsFactors = FALSE
  )
  is_qc <- seq_len(n) <= 4L
  df$f1[1] <- NA_real_    # QC row NA must stay NA
  df$f1[10] <- NA_real_   # non-QC NA must be imputed
  df$f2[15] <- NA_real_
  df$f3[20] <- NA_real_

  res <- hybrid_imputation(
    df,
    target_cols = c("f1", "f2", "f3"),
    is_qc = is_qc,
    oobe_threshold = 0.1,
    control_RF = list(ntree = 20, maxiter = 2, verbose = FALSE)
  )

  expect_named(res, c("hybrid_rf_lcmd", "rf", "lcmd", "oob"))
  expect_equal(nrow(res$hybrid_rf_lcmd), n)
  expect_equal(nrow(res$rf), n)
  expect_equal(nrow(res$lcmd), n)

  # QC row NA remains untouched across all three outputs
  expect_true(is.na(res$hybrid_rf_lcmd$f1[1]))
  expect_true(is.na(res$rf$f1[1]))
  expect_true(is.na(res$lcmd$f1[1]))

  # Non-QC NAs are imputed
  expect_false(anyNA(res$hybrid_rf_lcmd[!is_qc, c("f1", "f2", "f3")]))
  expect_true(is.numeric(res$oob))
  expect_named(res$oob, c("f1", "f2", "f3"))
})
