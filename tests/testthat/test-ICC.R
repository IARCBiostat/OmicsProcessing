test_that("calculate_ICC and calculate_ICC_parallel agree and work without foreach attached", {
  set.seed(1)
  df_icc <- data.frame(
    s1 = rnorm(4, 10, 2), s2 = rnorm(4, 10, 2), s3 = rnorm(4, 10, 2), s4 = rnorm(4, 10, 2),
    q1 = rnorm(4, 10, 0.2), q2 = rnorm(4, 10, 0.2), q3 = rnorm(4, 10, 0.2),
    row.names = paste0("feat_", 1:4)
  )

  icc_seq <- calculate_ICC(df_icc, 1:4, 5:7)
  foreach::registerDoSEQ()
  icc_par <- calculate_ICC_parallel(df_icc, 1:4, 5:7)

  expect_named(icc_seq, rownames(df_icc))
  expect_named(icc_par, rownames(df_icc))
  expect_equal(icc_par, icc_seq, tolerance = 1e-6)
  expect_true(all(icc_par >= 0 & icc_par <= 1))
})

test_that("calculate_ICC_parallel works with a registered parallel cluster", {
  set.seed(2)
  df_icc <- data.frame(
    s1 = rnorm(3, 10, 2), s2 = rnorm(3, 10, 2), s3 = rnorm(3, 10, 2), s4 = rnorm(3, 10, 2),
    q1 = rnorm(3, 10, 0.2), q2 = rnorm(3, 10, 0.2), q3 = rnorm(3, 10, 0.2),
    row.names = paste0("f", 1:3)
  )

  cl <- register_cluster(2)
  on.exit(unregister_cluster(cl), add = TRUE)

  icc_par <- calculate_ICC_parallel(df_icc, 1:4, 5:7)
  icc_seq <- calculate_ICC(df_icc, 1:4, 5:7)
  expect_equal(icc_par, icc_seq, tolerance = 1e-6)
})

test_that("calculate_ICC and calculate_ICC_parallel handle 1-row, 0-row, and failing-fit rows", {
  set.seed(3)
  df_one <- data.frame(
    s1 = 10, s2 = 12, s3 = 8, s4 = 11,
    q1 = 10.1, q2 = 9.9, q3 = 10.0,
    row.names = "only_feat"
  )
  foreach::registerDoSEQ()
  expect_named(calculate_ICC_parallel(df_one, 1:4, 5:7), "only_feat")
  expect_equal(calculate_ICC_parallel(df_one, 1:4, 5:7), calculate_ICC(df_one, 1:4, 5:7), tolerance = 1e-6)

  df_empty <- df_one[0, , drop = FALSE]
  expect_length(calculate_ICC(df_empty, 1:4, 5:7), 0L)
  expect_length(calculate_ICC_parallel(df_empty, 1:4, 5:7), 0L)

  df_bad <- rbind(df_one, bad_feat = rep(NA_real_, 7))
  res_par <- calculate_ICC_parallel(df_bad, 1:4, 5:7)
  expect_length(res_par, 2L)
  expect_false(is.na(res_par["only_feat"]))
  expect_true(is.na(res_par["bad_feat"]))
})
