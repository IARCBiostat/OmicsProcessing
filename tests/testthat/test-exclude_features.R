test_that("exclude_features validates thresholds and returns id_features_exclude", {
  df_f <- data.frame(f1 = c(NA, NA, 1), f2 = c(1, 2, 3), row.names = c("S1", "S2", "S3"))
  res_f <- exclude_features(df_f, missing_pct_feature = 0.5)
  expect_identical(colnames(res_f$df), "f2")
  expect_identical(rownames(res_f$df), c("S1", "S2", "S3"))
  expect_identical(res_f$id_features_exclude, "f1")

  expect_error(exclude_features(df_f), "missing_pct_feature")
  expect_error(exclude_features(df_f, 1.5), "missing_pct_feature")
  expect_error(exclude_features(df_f, -0.1), "missing_pct_feature")
})
