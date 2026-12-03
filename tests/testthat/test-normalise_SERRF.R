test_that("normalise_SERRF handles valid input", {
  set.seed(123)
  df <- data.frame(
    Feature1 = rnorm(12, mean = 100, sd = 10),
    Feature2 = rnorm(12, mean = 100, sd = 10),
    Feature3 = rnorm(12, mean = 100, sd = 10),
    Samplename = paste0("Sample", 1:12),
    batch = factor(rep(c("A", "B"), each = 6))
  )
  is_qc <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)

  result <- normalise_SERRF(
    df = df,
    target_cols = c("Feature1", "Feature2", "Feature3"),
    is_qc = is_qc,
    strata_col = "batch",
    num_screen_SERRF = 2
  )

  expect_equal(dim(result), dim(df))
  expect_true(all(c("Feature1", "Feature2", "Feature3") %in% colnames(result)))
  expect_false(any(is.na(result[, c("Feature1", "Feature2", "Feature3")])))
})

test_that("normalise_SERRF uses dummy strata when none provided", {
  set.seed(99)
  df <- data.frame(
    Feature1 = rnorm(10, mean = 100, sd = 10),
    Feature2 = rnorm(10, mean = 100, sd = 10),
    Feature3 = rnorm(10, mean = 100, sd = 10),
    Feature4 = rnorm(10, mean = 100, sd = 10),
    sample_id = paste0("S", seq_len(10)),
    stringsAsFactors = FALSE
  )
  is_qc <- c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE)
  # df <- data.frame(
  #   Feature1 = rnorm(8),
  #   Feature2 = rnorm(8),
  #   sample_id = paste0("S", seq_len(8))
  # )
  # is_qc <- c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE)

  result <- normalise_SERRF(
    df = df,
    target_cols = c("Feature1", "Feature2", "Feature3", "Feature4"),
    is_qc = is_qc,
    num_screen_SERRF = 2
  )

  expect_equal(names(result), names(df))
  expect_equal(dim(result), dim(df))
  expect_false(any(is.na(result[, c("Feature1", "Feature2", "Feature3", "Feature4")])))
})

test_that("normalise_SERRF_ errors on NA in target features", {
  df <- data.frame(
    Feature1 = c(1, NA, 3, 4),
    batch = factor(c("A", "A", "B", "B"))
  )
  expect_error(
    normalise_SERRF(df, target_cols = "Feature1", is_qc = c(TRUE, TRUE, FALSE, FALSE), strata_col = "batch"),
    "contain NA values"
  )
})

test_that("normalise_SERRF drops temporary factor column when coercing strata", {
  set.seed(1234)
  df <- data.frame(
    Feature1 = rnorm(10, mean = 100, sd = 10),
    Feature2 = rnorm(10, mean = 100, sd = 10),
    Feature3 = rnorm(10, mean = 100, sd = 10),
    Feature4 = rnorm(10, mean = 100, sd = 10),
    batch = rep(c("A", "B"), each = 5),
    stringsAsFactors = FALSE
  )
  is_qc <- c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE)

  result <- normalise_SERRF(
    df = df,
    target_cols = c("Feature1", "Feature2", "Feature3", "Feature4"),
    is_qc = is_qc,
    strata_col = "batch",
    num_screen_SERRF = 2
  )

  expect_false(any(grepl("_factor$", names(result))))
  expect_true("batch" %in% names(result))
  expect_equal(unique(result$batch), unique(df$batch))
})

test_that("normalise_SERRF errors on non-numeric target features", {
  df <- data.frame(
    Feature1 = as.character(c(1, 2, 3, 4)),
    batch = factor(c("A", "A", "B", "B"))
  )
  expect_error(
    normalise_SERRF(df, target_cols = "Feature1", is_qc = c(TRUE, TRUE, FALSE, FALSE), strata_col = "batch"),
    "must be numeric"
  )
})

test_that("normalise_SERRF normalises synthetic data with drift", {
  set.seed(42)

  make_test_df <- function() {
    n_per_batch <- 10 # 6 samples + 4 QCs per batch
    batches <- c("Batch1", "Batch2")

    df <- do.call(rbind, lapply(batches, function(b) {
      qc <- data.frame(
        Feature1 = rnorm(4, mean = 10),
        Feature2 = rnorm(4, mean = 50),
        Feature3 = rnorm(4, mean = 100),
        Samplename = paste0("QC_", seq_len(4), "_", b),
        batch = b,
        is_qc = TRUE
      )

      drift <- seq(0, 1, length.out = 6)
      sample <- data.frame(
        Feature1 = rnorm(6, mean = 10) + drift * 3,
        Feature2 = rnorm(6, mean = 50) + drift * 5,
        Feature3 = rnorm(6, mean = 100) + drift * 10,
        Samplename = paste0("Sample_", seq_len(6), "_", b),
        batch = b,
        is_qc = FALSE
      )

      rbind(qc, sample)
    }))

    df$batch <- factor(df$batch)
    df <- df[order(df$batch, df$is_qc), ]
    rownames(df) <- NULL
    return(df)
  }

  df_test <- make_test_df()

  result <- normalise_SERRF(
    df = df_test,
    target_cols = c("Feature1", "Feature2", "Feature3"),
    is_qc = df_test$is_qc,
    strata_col = "batch",
    num_screen_SERRF = 2
  )

  expect_equal(dim(result), dim(df_test))
  expect_true(all(c("Feature1", "Feature2", "Feature3") %in% colnames(result)))
  expect_false(any(is.na(result[, c("Feature1", "Feature2", "Feature3")])))
  expect_equal(unique(result$batch), unique(df_test$batch))
})

test_that("normalise_SERRF caps num_screen_SERRF with a warning instead of looping infinitely", {
  set.seed(1)
  df_small <- data.frame(
    F1 = rnorm(20, 100, 10),
    F2 = rnorm(20, 200, 15),
    F3 = rnorm(20, 300, 20),
    batch = factor(rep(c("B1", "B2"), each = 10))
  )
  is_qc_small <- rep(c(rep(TRUE, 4), rep(FALSE, 6)), 2)

  expect_warning(
    res <- normalise_SERRF(
      df = df_small,
      target_cols = c("F1", "F2", "F3"),
      is_qc = is_qc_small,
      strata_col = "batch"
    ),
    "exceeds the number of available predictor features"
  )
  expect_equal(dim(res), dim(df_small))
  expect_false(anyNA(res[, c("F1", "F2", "F3")]))
})

test_that("normalise_SERRF validates feature count and num_screen_SERRF", {
  df_one <- data.frame(
    F1 = rnorm(10, 100, 10),
    batch = factor(rep("B1", 10))
  )
  expect_error(
    normalise_SERRF(df_one, target_cols = "F1", is_qc = rep(c(TRUE, FALSE), 5), strata_col = "batch"),
    "requires at least 2 target features"
  )

  df_two <- data.frame(
    F1 = rnorm(10, 100, 10),
    F2 = rnorm(10, 200, 10),
    batch = factor(rep("B1", 10))
  )
  expect_error(
    normalise_SERRF(df_two, target_cols = c("F1", "F2"), is_qc = rep(c(TRUE, FALSE), 5), strata_col = "batch", num_screen_SERRF = 0),
    "positive integer"
  )
})

test_that("normalise_SERRF is invariant to column order, deterministic across num_threads, and preserves caller RNG", {
  set.seed(821)
  n_tot <- 80
  p_s <- 15
  is_qc <- rep(c(TRUE, FALSE, FALSE, FALSE), length.out = n_tot)
  serrf_mat <- matrix(stats::rlnorm(n_tot * p_s, meanlog = 8, sdlog = 0.5), n_tot, p_s)
  colnames(serrf_mat) <- paste0("f", seq_len(p_s))
  serrf_df <- as.data.frame(serrf_mat)

  set.seed(777)
  expected_u <- stats::runif(1)

  set.seed(777)
  invisible(capture.output(
    r_fwd <- normalise_SERRF(serrf_df, target_cols = colnames(serrf_df), is_qc = is_qc, seed = 821, num_threads = 1L)
  ))
  after_u <- stats::runif(1)
  expect_identical(after_u, expected_u)

  invisible(capture.output(
    r_rev <- normalise_SERRF(
      serrf_df[, rev(colnames(serrf_df))],
      target_cols = rev(colnames(serrf_df)),
      is_qc = is_qc,
      seed = 821,
      num_threads = 1L
    )
  ))
  expect_identical(r_fwd, r_rev[, colnames(r_fwd)])

  invisible(capture.output(
    r_t2 <- normalise_SERRF(serrf_df, target_cols = colnames(serrf_df), is_qc = is_qc, seed = 821, num_threads = 2L)
  ))
  expect_identical(r_fwd, r_t2)

  # Prepending an unrelated feature that is not selected as a predictor must not alter f1 via RNG drift
  df_extra <- cbind(extra_const = rep(1, n_tot), serrf_df)
  invisible(capture.output(
    r_extra <- normalise_SERRF(df_extra, target_cols = colnames(df_extra), is_qc = is_qc, seed = 821, num_threads = 1L)
  ))
  expect_identical(r_fwd$f1, r_extra$f1)
})

test_that("normalise_SERRF validates is_qc, strata_col NAs, num_threads, and avoids Inf on negative inputs", {
  set.seed(42)
  df_base <- data.frame(
    F1 = -abs(stats::rnorm(12, 10, 2)),
    F2 = stats::rnorm(12, 10, 2),
    F3 = stats::rnorm(12, 10, 2),
    batch = factor(rep(c("A", "B"), each = 6))
  )
  is_qc <- rep(c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE), 2)

  # All-negative feature emits a non-positive warning in multiplicative mode
  # but produces no Inf, and runs cleanly without warning in additive mode
  expect_warning(
    invisible(capture.output(
      res_neg <- normalise_SERRF(df_base, c("F1", "F2", "F3"), is_qc = is_qc, strata_col = "batch", num_screen_SERRF = 2, seed = 1)
    )),
    "scale_mode = 'additive'"
  )
  expect_false(any(is.infinite(res_neg$F1)))
  expect_false(anyNA(res_neg$F1))

  expect_no_warning(
    invisible(capture.output(
      res_add <- normalise_SERRF(df_base, c("F1", "F2", "F3"), is_qc = is_qc, strata_col = "batch", num_screen_SERRF = 2, seed = 1, scale_mode = "additive")
    ))
  )
  expect_false(any(is.infinite(res_add$F1)))
  expect_false(anyNA(res_add$F1))

  expect_error(normalise_SERRF(df_base, c("F1", "F2", "F3"), is_qc = NULL, strata_col = "batch"), "is_qc")
  expect_error(normalise_SERRF(df_base, c("F1", "F2", "F3"), is_qc = is_qc, strata_col = "batch", num_threads = 0), "num_threads")

  df_na_batch <- df_base
  df_na_batch$batch[1] <- NA
  expect_error(normalise_SERRF(df_na_batch, c("F1", "F2", "F3"), is_qc = is_qc, strata_col = "batch"), "NA values")
})

test_that("normalise_SERRF handles skewed raw intensities symmetrically and supports additive mode on log1p/zero-median data", {
  set.seed(123)
  # Skewed raw intensities (mean >> median) with known multiplicative drift
  n <- 80
  is_qc <- rep(c(TRUE, FALSE, FALSE, FALSE), length.out = n)
  t_run <- seq(0, 1, length.out = n)
  drift <- 1 + 0.6 * t_run
  mat <- matrix(0, nrow = n, ncol = 12)
  for (j in seq_len(12)) {
    base <- ifelse(is_qc, stats::rlnorm(n, 8, 0.05), stats::rlnorm(n, 8, 1.2))
    mat[, j] <- base * drift
  }
  df_raw <- as.data.frame(mat)
  colnames(df_raw) <- paste0("F", seq_len(12))

  invisible(capture.output(
    res_mult <- normalise_SERRF(df_raw, colnames(df_raw), is_qc = is_qc, scale_mode = "multiplicative", seed = 1)
  ))
  expect_false(anyNA(res_mult))
  expect_true(all(is.finite(as.matrix(res_mult))))
  # QC RSD substantially reduced
  raw_qc_rsd <- stats::sd(df_raw$F1[is_qc]) / mean(df_raw$F1[is_qc])
  norm_qc_rsd <- stats::sd(res_mult$F1[is_qc]) / mean(res_mult$F1[is_qc])
  expect_lt(norm_qc_rsd, raw_qc_rsd * 0.5)

  # Log-transformed data with additive drift and zero-median/negative feature
  df_log <- as.data.frame(log1p(mat))
  colnames(df_log) <- paste0("F", seq_len(12))
  df_log$F1 <- df_log$F1 - stats::median(df_log$F1) # median == 0, contains negatives

  expect_no_warning(
    invisible(capture.output(
      res_add <- normalise_SERRF(df_log, colnames(df_log), is_qc = is_qc, scale_mode = "additive", seed = 1)
    ))
  )
  expect_false(anyNA(res_add))
  expect_true(all(is.finite(as.matrix(res_add))))
  expect_lt(stats::sd(res_add$F1[is_qc]), stats::sd(df_log$F1[is_qc]) * 0.5)
})
