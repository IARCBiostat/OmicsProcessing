test_that("data_check validates col_samples in data_meta_samples and threshold bounds", {
  df_dc <- data.frame(ID = c("S1", "S2"), f1 = c(1, 2))
  ms_bad <- data.frame(WRONG_ID = c("S1", "S2"), batch = c("B1", "B1"))
  ms_ok <- data.frame(ID = c("S1", "S2"), batch = c("B1", "B1"))

  expect_error(
    data_check(df_dc, NULL, ms_bad, col_samples = "ID"),
    "data_meta_samples"
  )
  expect_error(
    data_check(df_dc, NULL, ms_ok, col_samples = "ID", exclusion_extreme_feature = TRUE, missing_pct_feature = 2.5),
    "missing_pct_feature"
  )
  expect_error(
    data_check(df_dc, NULL, ms_ok, col_samples = "ID", exclusion_extreme_sample = TRUE, missing_pct_sample = -0.2),
    "missing_pct_sample"
  )
  expect_true(
    data_check(df_dc, NULL, ms_ok, col_samples = "ID", exclusion_extreme_feature = TRUE, missing_pct_feature = 0.5)
  )
})
