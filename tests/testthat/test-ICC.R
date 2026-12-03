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

test_that("calculate_ICC and calculate_ICC_parallel support log_transform and batch adjustment", {
  set.seed(42)
  # 30 samples + 12 QCs across 3 batches with a strong additive batch offset (+8 in B2, +16 in B3)
  # Biological SD = 2, within-batch technical SD = 0.2 -> true within-batch ICC ~ 4 / (4 + 0.04) = 0.99
  n_s <- 30L
  n_q <- 12L
  batch_s <- rep(c("B1", "B2", "B3"), each = 10L)
  batch_q <- rep(c("B1", "B2", "B3"), each = 4L)
  offset_map <- c(B1 = 0, B2 = 8, B3 = 16)

  y_log_s <- 10 + offset_map[batch_s] + rnorm(n_s, 0, 2)
  y_log_q <- 10 + offset_map[batch_q] + rnorm(n_q, 0, 0.2)
  # Raw right-skewed intensities (2^y_log)
  row_raw <- c(2^y_log_s, 2^y_log_q)
  row_log <- c(y_log_s, y_log_q)
  row_zero <- c(0, rep(5, n_s + n_q - 1L))

  df_mb <- as.data.frame(rbind(feat_raw = row_raw, feat_log = row_log, feat_zero = row_zero))
  colnames(df_mb) <- c(paste0("S", seq_len(n_s)), paste0("Q", seq_len(n_q)))
  id_s <- paste0("S", seq_len(n_s))
  id_q <- paste0("Q", seq_len(n_q))
  batch_all <- c(batch_s, batch_q)

  # Without batch adjustment, batch shift inflates QC variance and crushes ICC
  icc_unadj <- calculate_ICC(df_mb["feat_log", , drop = FALSE], id_s, id_q)
  icc_adj <- calculate_ICC(df_mb["feat_log", , drop = FALSE], id_s, id_q, batch = batch_all)
  expect_lt(icc_unadj[["feat_log"]], 0.3)
  expect_gt(icc_adj[["feat_log"]], 0.9)

  # log2 transform on raw 2^y_log matches un-transformed y_log exactly
  icc_log2 <- calculate_ICC(df_mb, id_s, id_q, log_transform = "log2", batch = batch_all)
  expect_equal(icc_log2[["feat_raw"]], icc_adj[["feat_log"]], tolerance = 1e-6)
  expect_true(is.na(icc_log2[["feat_zero"]])) # <= 0 returns NA safely for log2

  # log1p handles zeros without crashing
  icc_log1p <- calculate_ICC(df_mb["feat_raw", , drop = FALSE], id_s, id_q, log_transform = "log1p", batch = batch_all)
  expect_gt(icc_log1p[["feat_raw"]], 0.9)

  # Parallel agrees with sequential for log_transform + batch (including 2-worker cluster)
  cl <- register_cluster(2)
  on.exit(unregister_cluster(cl), add = TRUE)
  icc_par <- calculate_ICC_parallel(df_mb, id_s, id_q, log_transform = "log2", batch = batch_all)
  expect_equal(icc_par, icc_log2, tolerance = 1e-6)

  # Bad batch length errors cleanly
  expect_error(
    calculate_ICC(df_mb, id_s, id_q, batch = c("B1", "B2")),
    "`batch` must have length"
  )
})
