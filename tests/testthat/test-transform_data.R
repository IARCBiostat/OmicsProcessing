test_that("transform_data skips Log10 methods cleanly when zero values are present", {
  df_zero <- data.frame(f1 = c(0, 1, 2, 3, 4), f2 = c(1, 2, 3, 4, 5))

  for (meth in c("Log10", "Log10Capped", "Log10ExclExtremes")) {
    res <- transform_data(df_zero, meth)
    expect_identical(res$transformation_method, FALSE)
    expect_identical(res$centre_scale, FALSE)
    expect_false(any(is.nan(res$df$f1)))
    expect_equal(res$df, df_zero)
  }

  df_pos <- data.frame(f1 = c(1, 2, 3, 4, 5), f2 = c(10, 20, 30, 40, 50))
  res_log <- transform_data(df_pos, "Log10")
  expect_identical(res_log$transformation_method, "Log10")
  expect_false(anyNA(res_log$df))

  res_ir <- transform_data(df_zero, "InvRank")
  expect_identical(res_ir$transformation_method, "InvRank")
  expect_false(anyNA(res_ir$df))
})
