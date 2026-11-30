test_that("exclude_samples validates thresholds and preserves 1-col rownames", {
  df_1 <- data.frame(f1 = c(1, 2, NA), row.names = c("S1", "S2", "S3"))
  res_s <- exclude_samples(df_1, missing_pct_sample = 0.5)
  expect_s3_class(res_s$df, "data.frame")
  expect_false(inherits(res_s$df, "tbl_df"))
  expect_identical(rownames(res_s$df), c("S1", "S2"))
  expect_identical(res_s$id_samples_exclude, "S3")

  expect_error(exclude_samples(df_1), "missing_pct_sample")
  expect_error(exclude_samples(df_1, -0.1), "missing_pct_sample")
  expect_error(exclude_samples(df_1, 1.5), "missing_pct_sample")
})
