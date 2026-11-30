test_that("impute_data handles all-NA columns in 1/5th and runs RF without hardcoding 7 cores", {
  df_na <- data.frame(
    f1 = c(NA_real_, NA_real_, NA_real_),
    f2 = c(1, 2, NA_real_),
    row.names = c("S1", "S2", "S3")
  )
  expect_no_warning(res_fifth <- impute_data(df_na, imputation_method = "1/5th"))
  expect_true(all(is.na(res_fifth$f1)))
  expect_equal(res_fifth$f2[3], 0.2)
  expect_identical(rownames(res_fifth), c("S1", "S2", "S3"))

  set.seed(1)
  df_rf <- data.frame(
    f1 = c(1, NA, 3, 4, 5, 6),
    f2 = c(2, 4, NA, 8, 10, 12),
    row.names = paste0("S", 1:6)
  )
  before_conns <- nrow(showConnections())
  res_rf <- impute_data(df_rf, imputation_method = "RF", n_cores = 1L)
  expect_false(anyNA(res_rf))
  expect_identical(rownames(res_rf), rownames(df_rf))
  expect_equal(nrow(showConnections()), before_conns)
})
