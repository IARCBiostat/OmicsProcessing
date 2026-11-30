test_that("filter_case_control preserves 1-column data frame structure and rownames", {
  df_cc <- data.frame(f1 = c(10, 20, 30), row.names = c("S1", "S2", "S3"))
  meta_cc <- data.frame(ID = c("S1", "S2", "S3"), pair = c("P1", "P1", "P2"))

  out <- filter_case_control(df_cc, meta_cc, col_case_control = "pair", col_samples = "ID")
  expect_s3_class(out$df, "data.frame")
  expect_identical(rownames(out$df), c("S1", "S2"))
  expect_identical(colnames(out$df), "f1")
  expect_identical(out$id_samples_casecontrol, "S3")
  expect_identical(out$df_meta_samples$ID, c("S1", "S2"))
})
