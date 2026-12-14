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
  expect_warning(
    res_par <- calculate_ICC_parallel(df_bad, 1:4, 5:7),
    "1 of 2 feature\\(s\\).*fewer than 3 usable values \\(1\\): bad_feat"
  )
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
  expect_warning(
    icc_log2 <- calculate_ICC(df_mb, id_s, id_q, log_transform = "log2", batch = batch_all),
    "values outside the log2 domain \\(1\\): feat_zero"
  )
  expect_equal(icc_log2[["feat_raw"]], icc_adj[["feat_log"]], tolerance = 1e-6)
  expect_true(is.na(icc_log2[["feat_zero"]])) # <= 0 returns NA safely for log2

  # log1p handles zeros without crashing
  icc_log1p <- calculate_ICC(df_mb["feat_raw", , drop = FALSE], id_s, id_q, log_transform = "log1p", batch = batch_all)
  expect_gt(icc_log1p[["feat_raw"]], 0.9)

  # Parallel agrees with sequential for log_transform + batch (including 2-worker cluster)
  cl <- register_cluster(2)
  on.exit(unregister_cluster(cl), add = TRUE)
  # The warning is raised by the calling function, so it also appears with workers
  expect_warning(
    icc_par <- calculate_ICC_parallel(df_mb, id_s, id_q, log_transform = "log2", batch = batch_all),
    "values outside the log2 domain \\(1\\): feat_zero"
  )
  expect_equal(icc_par, icc_log2, tolerance = 1e-6)

  # Bad batch length errors cleanly
  expect_error(
    calculate_ICC(df_mb, id_s, id_q, batch = c("B1", "B2")),
    "`batch` must have length"
  )
})

test_that("ICC functions report NA features once, grouped by reason", {
  set.seed(7)
  n_s <- 8L
  n_q <- 4L
  cols <- c(paste0("S", seq_len(n_s)), paste0("Q", seq_len(n_q)))
  good <- function() c(rnorm(n_s, 10, 2), rnorm(n_q, 10, 0.2))
  df <- as.data.frame(rbind(
    ok_1 = good(),
    has_zero = c(0, abs(good())[-1]),
    ok_2 = good(),
    all_na = rep(NA_real_, n_s + n_q),
    two_values = c(5, 6, rep(NA_real_, n_s + n_q - 2L))
  ))
  colnames(df) <- cols
  id_s <- cols[seq_len(n_s)]
  id_q <- cols[n_s + seq_len(n_q)]

  collect <- function(expr) {
    msgs <- character()
    value <- withCallingHandlers(expr, warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    list(value = value, warnings = msgs)
  }

  seq_res <- collect(calculate_ICC(df, id_s, id_q, log_transform = "log2"))
  expect_length(seq_res$warnings, 1L)
  expect_match(seq_res$warnings, "ICC could not be calculated for 3 of 5 feature\\(s\\)")
  expect_match(seq_res$warnings, "values outside the log2 domain \\(1\\): has_zero")
  expect_match(seq_res$warnings, "fewer than 3 usable values \\(2\\): all_na, two_values")
  expect_identical(names(seq_res$value)[is.na(seq_res$value)], c("has_zero", "all_na", "two_values"))

  foreach::registerDoSEQ()
  par_res <- collect(calculate_ICC_parallel(df, id_s, id_q, log_transform = "log2"))
  expect_identical(par_res$warnings, seq_res$warnings)
  expect_equal(par_res$value, seq_res$value, tolerance = 1e-6)

  # No warning when every feature can be calculated
  expect_no_warning(calculate_ICC(df[c("ok_1", "ok_2"), ], id_s, id_q, log_transform = "log2"))

  # More than five features for one reason are abbreviated
  many <- as.data.frame(matrix(NA_real_, nrow = 7, ncol = n_s + n_q, dimnames = list(paste0("na_", 1:7), cols)))
  many_res <- collect(calculate_ICC(many, id_s, id_q))
  expect_match(many_res$warnings, "fewer than 3 usable values \\(7\\): na_1, na_2, na_3, na_4, na_5, \\.\\.\\.")
})

test_that("ICC functions check id_samples and id_qc before fitting", {
  set.seed(8)
  df <- as.data.frame(matrix(rnorm(3 * 7, 10), nrow = 3))
  colnames(df) <- c("S1", "S2", "S3", "S4", "Q1", "Q2", "Q3")
  rownames(df) <- paste0("f", 1:3)
  foreach::registerDoSEQ()

  for (fun in list(calculate_ICC, calculate_ICC_parallel)) {
    # A column in both selections, by name
    expect_error(
      fun(df, c("S1", "S2", "S3", "Q1"), c("Q1", "Q2", "Q3")),
      "must not share columns. Found in both: Q1"
    )
    # The same overlap when one selection is given by position
    expect_error(
      fun(df, 1:5, c("Q1", "Q2", "Q3")),
      "must not share columns. Found in both: Q1"
    )
    # A column listed twice
    expect_error(
      fun(df, c("S1", "S1", "S2"), c("Q1", "Q2", "Q3")),
      "`id_samples` lists the same column more than once: S1"
    )
    # Columns that are not in df
    expect_error(
      fun(df, c("S1", "S2", "S9"), c("Q1", "Q2", "Q3")),
      "`id_samples` refers to column\\(s\\) not in `df`: S9"
    )
    expect_error(
      fun(df, 1:4, 5:8),
      "`id_qc` refers to column\\(s\\) not in `df`: 8"
    )
  }

  # Valid selections by name and by position give the same result
  by_name <- calculate_ICC(df, c("S1", "S2", "S3", "S4"), c("Q1", "Q2", "Q3"))
  by_position <- calculate_ICC(df, 1:4, 5:7)
  expect_equal(by_name, by_position)
})
