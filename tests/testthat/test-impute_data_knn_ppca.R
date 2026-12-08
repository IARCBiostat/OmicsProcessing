test_that("impute_data('KNN') accurately recovers multi-scale positively and negatively correlated features", {
  set.seed(821)
  z <- stats::rnorm(100)
  f1 <- (10 + z) * 1e-3
  f2_pos <- (10 + z + stats::rnorm(100, sd = 0.05)) * 1e3
  f2_neg <- (10 - z + stats::rnorm(100, sd = 0.05)) * 1e3
  noise <- matrix(stats::rnorm(100 * 12, mean = 10, sd = 1) * 1e-3, 100, 12)

  # Positively correlated partner at 1e6x scale
  knn_df_pos <- as.data.frame(cbind(f1, f2_pos, noise))
  colnames(knn_df_pos) <- c("f1_target", "f2_corr_bigscale", paste0("noise_", 1:12))
  rownames(knn_df_pos) <- paste0("s", 1:100)
  miss_idx <- 1:10
  true_f1 <- knn_df_pos$f1_target[miss_idx]
  knn_df_pos$f1_target[miss_idx] <- NA_real_

  imp_pos <- impute_data(knn_df_pos, imputation_method = "KNN")
  expect_false(anyNA(imp_pos))
  expect_identical(rownames(imp_pos), rownames(knn_df_pos))
  expect_gt(stats::cor(imp_pos$f1_target[miss_idx], true_f1), 0.95)
  expect_equal(imp_pos$f1_target[-miss_idx], knn_df_pos$f1_target[-miss_idx])

  # Negatively correlated partner at 1e6x scale
  knn_df_neg <- as.data.frame(cbind(f1, f2_neg, noise))
  colnames(knn_df_neg) <- c("f1_target", "f2_neg_bigscale", paste0("noise_", 1:12))
  rownames(knn_df_neg) <- paste0("s", 1:100)
  knn_df_neg$f1_target[miss_idx] <- NA_real_

  imp_neg <- impute_data(knn_df_neg, imputation_method = "KNN")
  expect_false(anyNA(imp_neg))
  expect_gt(stats::cor(imp_neg$f1_target[miss_idx], true_f1), 0.95)
})

test_that("impute_data('KNN') preserves caller RNG state, handles small panels, constant cols, and 'id' column", {
  set.seed(999)
  expected_draw <- stats::rnorm(1)

  set.seed(999)
  df_small <- data.frame(
    id = c(1, 2, NA, 4, 5),
    const_f = c(10, NA, 10, 10, 10),
    other = c(2, 4, 6, 8, 10),
    row.names = paste0("R", 1:5)
  )
  imp <- impute_data(df_small, imputation_method = "KNN")
  after_draw <- stats::rnorm(1)

  expect_identical(after_draw, expected_draw)
  expect_false(anyNA(imp))
  expect_identical(rownames(imp), rownames(df_small))
  expect_equal(imp$const_f[2], 10)
  expect_equal(imp$id[3], 3, tolerance = 1e-4)
})

test_that("impute_data('PPCA') runs cleanly on standard and narrow (< 3 cols) data frames", {
  set.seed(42)
  df_ppca <- data.frame(
    f1 = stats::rnorm(25, 100, 10),
    f2 = stats::rnorm(25, 0.01, 0.001),
    f3 = stats::rnorm(25, 50, 5),
    f4 = stats::rnorm(25, 10, 2),
    row.names = paste0("S", 1:25)
  )
  df_ppca[1, 1] <- NA_real_
  df_ppca[2, 2] <- NA_real_

  res <- impute_data(df_ppca, imputation_method = "PPCA")
  expect_s3_class(res, "data.frame")
  expect_identical(rownames(res), rownames(df_ppca))
  expect_false(anyNA(res))
  expect_true(res[1, 1] > 50 && res[1, 1] < 150)
  expect_true(res[2, 2] > 0 && res[2, 2] < 0.05)

  # Narrow 2-column matrix should not fail nPcs = 3
  df_narrow <- df_ppca[, 1:2]
  res_narrow <- impute_data(df_narrow, imputation_method = "PPCA")
  expect_false(anyNA(res_narrow))
  expect_identical(dim(res_narrow), dim(df_narrow))
})
