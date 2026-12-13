test_that("process_data(centre_scale = TRUE) centres and scales numeric features", {
  set.seed(1)
  df_cs <- data.frame(
    ID_sample = paste0("S", 1:20),
    f1 = rnorm(20, mean = 100, sd = 15),
    f2 = rnorm(20, mean = 500, sd = 50)
  )

  res_scaled <- process_data(
    data = df_cs,
    col_samples = "ID_sample",
    centre_scale = TRUE
  )

  expect_equal(mean(res_scaled$df_features$f1), 0, tolerance = 1e-8)
  expect_equal(sd(res_scaled$df_features$f1), 1, tolerance = 1e-8)
  expect_equal(mean(res_scaled$df_features$f2), 0, tolerance = 1e-8)
  expect_equal(sd(res_scaled$df_features$f2), 1, tolerance = 1e-8)
  expect_equal(res_scaled$df_features$ID_sample, df_cs$ID_sample)

  res_unscaled <- process_data(
    data = df_cs,
    col_samples = "ID_sample",
    centre_scale = FALSE
  )
  expect_equal(res_unscaled$df_features$f1, df_cs$f1)
  expect_equal(res_unscaled$df_features$f2, df_cs$f2)
})

test_that("process_data(centre_scale = TRUE) re-centres and scales after InvRank, outlier, and case_control", {
  set.seed(821)
  n <- 100
  p <- 10
  mat <- matrix(rnorm(n * p, mean = 50, sd = 10), nrow = n, ncol = p)
  colnames(mat) <- paste0("feat_", seq_len(p))
  df_in <- data.frame(sample_id = paste0("s", seq_len(n)), mat, check.names = FALSE)
  df_in[1, -1] <- 500
  meta_s <- data.frame(
    sample_id = df_in$sample_id,
    match_set = rep(seq_len(n / 2), each = 2),
    case_ctrl = rep(c(1L, 0L), times = n / 2)
  )

  res <- suppressWarnings(process_data(
    data = df_in,
    data_meta_samples = meta_s,
    col_samples = "sample_id",
    transformation = TRUE,
    transformation_method = "InvRank",
    outlier = TRUE,
    case_control = TRUE,
    col_case_control = "match_set",
    centre_scale = TRUE
  ))
  num <- res$df_features[, -1, drop = FALSE]
  expect_lt(nrow(num), n)
  expect_equal(max(abs(colMeans(num))), 0, tolerance = 1e-12)
  expect_equal(unname(apply(num, 2, sd)), rep(1, p), tolerance = 1e-12)
})

test_that("process_data(centre_scale = TRUE) guards constant columns without NaN", {
  df_const <- data.frame(
    ID_sample = paste0("S", 1:10),
    f1 = rep(42, 10),
    f2 = seq_len(10)
  )
  expect_warning(
    res <- process_data(data = df_const, col_samples = "ID_sample", centre_scale = TRUE),
    "Constant \\(zero-SD\\)"
  )
  expect_false(any(is.nan(res$df_features$f1)))
  expect_equal(res$df_features$f1, rep(0, 10))
  expect_equal(mean(res$df_features$f2), 0, tolerance = 1e-12)
  expect_equal(sd(res$df_features$f2), 1, tolerance = 1e-12)
})

test_that("transform_data returns consistent character labels and skips Log10 on non-positive values", {
  df_pos <- data.frame(f1 = c(1, 2, 3, 4), f2 = c(10, 20, 30, 40))
  df_zero <- data.frame(f1 = c(0, 2, 3, 4), f2 = c(10, 20, 30, 40))

  res_inv <- transform_data(df_pos, "InvRank")
  expect_identical(res_inv$transformation_method, "InvRank")
  expect_identical(res_inv$centre_scale, "FALSE")

  res_log <- transform_data(df_pos, "Log10")
  expect_identical(res_log$transformation_method, "Log10")
  expect_identical(res_log$centre_scale, "TRUE")

  for (m in c("Log10", "Log10Capped", "Log10ExclExtremes")) {
    expect_warning(
      res_skip <- transform_data(df_zero, m),
      paste0(m, " transformation was requested but skipped: non-positive values \\(<= 0\\) found in 1 feature\\(s\\): f1\\.")
    )
    expect_identical(res_skip$transformation_method, "FALSE")
    expect_identical(res_skip$centre_scale, "FALSE")
    expect_false(any(is.nan(res_skip$df$f1)))
    expect_equal(res_skip$df, df_zero)
  }
})

test_that("process_data warns when a log transformation is skipped", {
  df <- data.frame(
    sample_id = paste0("s", 1:6),
    f1 = c(0, 2, 3, 4, 5, 6),
    f2 = c(10, 20, 30, 40, 50, 60)
  )
  expect_warning(
    res <- process_data(
      data = df,
      col_samples = "sample_id",
      transformation = TRUE,
      transformation_method = "Log10"
    ),
    "Log10 transformation was requested but skipped"
  )
  # Data continues through the pipeline untransformed
  expect_equal(res$df_features$f1, df$f1)
  expect_equal(res$df_features$f2, df$f2)

  # Strictly positive data transforms without a warning
  df$f1[1] <- 1
  expect_no_warning(
    process_data(
      data = df,
      col_samples = "sample_id",
      transformation = TRUE,
      transformation_method = "Log10"
    )
  )
})
