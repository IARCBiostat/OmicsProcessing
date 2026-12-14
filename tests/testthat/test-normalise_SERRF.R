collect_warnings <- function(expr) {
  warns <- character(0)
  val <- withCallingHandlers(
    expr,
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = val, warnings = warns)
}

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

  result <- suppressWarnings(
    normalise_SERRF(
      df = df,
      target_cols = c("Feature1", "Feature2", "Feature3"),
      is_qc = is_qc,
      strata_col = "batch",
      num_screen_SERRF = 2
    )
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

  result <- suppressWarnings(
    normalise_SERRF(
      df = df,
      target_cols = c("Feature1", "Feature2", "Feature3", "Feature4"),
      is_qc = is_qc,
      num_screen_SERRF = 2
    )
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

  result <- suppressWarnings(
    normalise_SERRF(
      df = df,
      target_cols = c("Feature1", "Feature2", "Feature3", "Feature4"),
      is_qc = is_qc,
      strata_col = "batch",
      num_screen_SERRF = 2
    )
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
    df
  }

  df_test <- make_test_df()

  result <- suppressWarnings(
    normalise_SERRF(
      df = df_test,
      target_cols = c("Feature1", "Feature2", "Feature3"),
      is_qc = df_test$is_qc,
      strata_col = "batch",
      num_screen_SERRF = 2
    )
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

  out <- collect_warnings(
    normalise_SERRF(
      df = df_small,
      target_cols = c("F1", "F2", "F3"),
      is_qc = is_qc_small,
      strata_col = "batch"
    )
  )
  expect_true(any(grepl("exceeds the number of available predictor features", out$warnings)))
  expect_equal(dim(out$value), dim(df_small))
  expect_false(anyNA(out$value[, c("F1", "F2", "F3")]))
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
    r_fwd <- suppressWarnings(
      normalise_SERRF(serrf_df, target_cols = colnames(serrf_df), is_qc = is_qc, seed = 821, num_threads = 1L)
    )
  ))
  after_u <- stats::runif(1)
  expect_identical(after_u, expected_u)

  invisible(capture.output(
    r_rev <- suppressWarnings(
      normalise_SERRF(
        serrf_df[, rev(colnames(serrf_df))],
        target_cols = rev(colnames(serrf_df)),
        is_qc = is_qc,
        seed = 821,
        num_threads = 1L
      )
    )
  ))
  expect_identical(r_fwd, r_rev[, colnames(r_fwd)])

  invisible(capture.output(
    r_t2 <- suppressWarnings(
      normalise_SERRF(serrf_df, target_cols = colnames(serrf_df), is_qc = is_qc, seed = 821, num_threads = 2L)
    )
  ))
  expect_identical(r_fwd, r_t2)

  # Prepending an unrelated feature that is not selected as a predictor must not alter f1 via RNG drift
  df_extra <- cbind(extra_const = rep(1, n_tot), serrf_df)
  invisible(capture.output(
    r_extra <- suppressWarnings(
      normalise_SERRF(df_extra, target_cols = colnames(df_extra), is_qc = is_qc, seed = 821, num_threads = 1L)
    )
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
  # but produces no Inf, and emits NO non-positive warning in additive mode
  out_mult <- collect_warnings(
    invisible(capture.output(
      res_neg <- normalise_SERRF(df_base, c("F1", "F2", "F3"), is_qc = is_qc, strata_col = "batch", num_screen_SERRF = 2, seed = 1)
    ))
  )
  expect_true(any(grepl("scale_mode = 'additive'", out_mult$warnings)))
  expect_false(any(is.infinite(res_neg$F1)))
  expect_false(anyNA(res_neg$F1))

  out_add <- collect_warnings(
    invisible(capture.output(
      res_add <- normalise_SERRF(df_base, c("F1", "F2", "F3"), is_qc = is_qc, strata_col = "batch", num_screen_SERRF = 2, seed = 1, scale_mode = "additive")
    ))
  )
  expect_false(any(grepl("non-positive", out_add$warnings)))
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
    res_mult <- suppressWarnings(
      normalise_SERRF(df_raw, colnames(df_raw), is_qc = is_qc, scale_mode = "multiplicative", seed = 1)
    )
  ))
  expect_false(anyNA(res_mult))
  expect_true(all(is.finite(as.matrix(res_mult))))
  raw_qc_rsd <- stats::sd(df_raw$F1[is_qc]) / mean(df_raw$F1[is_qc])
  norm_qc_rsd <- stats::sd(res_mult$F1[is_qc]) / mean(res_mult$F1[is_qc])
  expect_lt(norm_qc_rsd, raw_qc_rsd * 0.5)

  df_log <- as.data.frame(log1p(mat))
  colnames(df_log) <- paste0("F", seq_len(12))
  df_log$F1 <- df_log$F1 - stats::median(df_log$F1)

  out_log <- collect_warnings(
    invisible(capture.output(
      res_add <- normalise_SERRF(df_log, colnames(df_log), is_qc = is_qc, scale_mode = "additive", seed = 1)
    ))
  )
  expect_false(any(grepl("non-positive", out_log$warnings)))
  expect_false(anyNA(res_add))
  expect_true(all(is.finite(as.matrix(res_add))))
  expect_lt(stats::sd(res_add$F1[is_qc]), stats::sd(df_log$F1[is_qc]) * 0.5)
})

test_that("normalise_SERRF errors on n_sample < 2 and warns on both small strata and N < 500 with Fan et al. 2019 citation", {
  set.seed(11)
  # n_sample == 1 in stratum B must error cleanly (previously crashed with dimnames error)
  df_one_s <- data.frame(
    F1 = rlnorm(10, 5, 0.2),
    F2 = rlnorm(10, 5, 0.2),
    F3 = rlnorm(10, 5, 0.2),
    batch = factor(c(rep("A", 7), rep("B", 3)))
  )
  is_qc_one <- c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)
  expect_error(
    normalise_SERRF(df_one_s, c("F1", "F2", "F3"), is_qc = is_qc_one, strata_col = "batch", num_screen_SERRF = 2),
    "at least 2 QC samples and 2 non-QC samples"
  )

  # Small stratum (n_qc = 4 < 8, n_sample = 4 < 5) AND N = 16 < 500 triggers BOTH warnings
  df_under <- data.frame(
    F1 = rlnorm(16, 5, 0.2),
    F2 = rlnorm(16, 5, 0.2),
    F3 = rlnorm(16, 5, 0.2),
    batch = factor(rep(c("B1", "B2"), each = 8))
  )
  is_qc_under <- rep(c(rep(TRUE, 4), rep(FALSE, 4)), 2)
  out_under <- collect_warnings(
    invisible(capture.output(
      normalise_SERRF(df_under, c("F1", "F2", "F3"), is_qc = is_qc_under, strata_col = "batch", num_screen_SERRF = 2, seed = 1)
    ))
  )
  expect_true(any(grepl("Underpowered stratum/strata", out_under$warnings)))
  expect_true(any(grepl("N = 16 total rows \\(< 500\\)", out_under$warnings)))
  expect_true(any(grepl("10\\.1021/acs\\.analchem\\.8b05592", out_under$warnings)))

  # N = 500 with well-powered strata (50 QCs, 200 samples per batch) emits ZERO warnings
  set.seed(12)
  n_big <- 500L
  df_big <- data.frame(
    F1 = rlnorm(n_big, 8, 0.3),
    F2 = rlnorm(n_big, 8, 0.3),
    F3 = rlnorm(n_big, 8, 0.3),
    batch = factor(rep(c("B1", "B2"), each = 250L))
  )
  is_qc_big <- rep(c(rep(TRUE, 50L), rep(FALSE, 200L)), 2L)
  expect_no_warning(
    invisible(capture.output(
      normalise_SERRF(df_big, c("F1", "F2", "F3"), is_qc = is_qc_big, strata_col = "batch", num_screen_SERRF = 2, seed = 1)
    ))
  )
})

test_that("normalise_SERRF excludes co-eluting degenerate ions via feature_group and exclude_rt_window", {
  set.seed(909)
  # Compound 1 has parent + 13C isotope at RT 2.50 / 2.51 carrying a huge biological case-control shift (+4.0 on log scale),
  # while 8 background features at other RTs carry ONLY shared technical drift.
  n <- 100L
  is_qc <- rep(c(TRUE, FALSE, FALSE, FALSE, FALSE), length.out = n)
  t_run <- seq(0, 1, length.out = n)
  tech_drift <- 1.5 * sin(2 * pi * t_run)
  bio_signal <- ifelse(is_qc, 0, rep(c(-2.0, 2.0), length.out = n))

  df_deg <- data.frame(
    `200.100@2.50` = 10 + bio_signal + tech_drift + rnorm(n, 0, 0.05),
    `201.103@2.51` = 8 + bio_signal + tech_drift + rnorm(n, 0, 0.05),
    check.names = FALSE
  )
  for (k in seq_len(8)) {
    nm <- sprintf("%03d.100@%.2f", 300 + k * 10, 4.0 + k * 0.5)
    df_deg[[nm]] <- 10 + tech_drift + rnorm(n, 0, 0.25)
  }
  fcols <- colnames(df_deg)

  # Without exclusion: isotope leaks biological signal into drift prediction, shrinking biological SD
  invisible(capture.output(
    res_leak <- suppressWarnings(
      normalise_SERRF(df_deg, fcols, is_qc = is_qc, scale_mode = "additive", num_screen_SERRF = 4, seed = 1)
    )
  ))
  # With exclude_rt_window = 0.05 (auto-parsed from "mass@rt"): isotope excluded -> biological signal preserved!
  invisible(capture.output(
    res_rt <- suppressWarnings(
      normalise_SERRF(df_deg, fcols, is_qc = is_qc, scale_mode = "additive",
                      num_screen_SERRF = 4, exclude_rt_window = 0.05, seed = 1)
    )
  ))
  # With explicit feature_group: identical to exclude_rt_window!
  fg <- c("comp1", "comp1", paste0("bg", 1:8))
  names(fg) <- fcols
  invisible(capture.output(
    res_grp <- suppressWarnings(
      normalise_SERRF(df_deg, fcols, is_qc = is_qc, scale_mode = "additive",
                      num_screen_SERRF = 4, feature_group = fg, seed = 1)
    )
  ))

  expect_identical(res_rt, res_grp)
  sd_bio_leak <- stats::sd(res_leak[["200.100@2.50"]][!is_qc])
  sd_bio_clean <- stats::sd(res_rt[["200.100@2.50"]][!is_qc])
  # Biological signal SD (~2.0) is better preserved when degenerate isotope is excluded
  expect_gt(sd_bio_clean, sd_bio_leak)
  expect_gt(sd_bio_clean, 1.5)
})

test_that("evaluate_serrf_cvrsd and return_diagnostics = TRUE compute held-out cvRSD and D-ratio cleanly", {
  set.seed(314)
  n <- 120L
  is_qc <- rep(c(TRUE, FALSE, FALSE, FALSE), length.out = n) # 30 QCs, 90 study samples across 2 batches
  batch <- factor(rep(c("B1", "B2"), each = 60L))
  t_run <- rep(seq(0, 1, length.out = 60L), 2L)
  drift <- 1 + 1.2 * t_run + ifelse(batch == "B2", 0.6, 0)

  mat <- matrix(0, nrow = n, ncol = 8L)
  for (j in seq_len(8L)) {
    base <- ifelse(is_qc, stats::rlnorm(n, 8, 0.05), stats::rlnorm(n, 8, 0.35))
    mat[, j] <- base * drift
  }
  df_cv <- as.data.frame(mat)
  colnames(df_cv) <- paste0("F", seq_len(8L))
  df_cv$batch <- batch

  # Preserve caller RNG
  set.seed(55)
  u_expected <- stats::runif(1)
  set.seed(55)
  diag <- evaluate_serrf_cvrsd(
    df = df_cv,
    target_cols = paste0("F", seq_len(8L)),
    is_qc = is_qc,
    strata_col = "batch",
    num_screen_SERRF = 5L,
    n_folds = 5L,
    seed = 42
  )
  expect_identical(stats::runif(1), u_expected)

  expect_named(diag, c("per_feature", "summary"))
  expect_equal(nrow(diag$per_feature), 8L)
  expect_true(all(c("feature", "raw_qc_rsd", "cv_qc_rsd", "raw_qc_mad_rsd",
                    "cv_qc_mad_rsd", "raw_qc_sd", "cv_qc_sd",
                    "raw_d_ratio", "cv_d_ratio") %in% colnames(diag$per_feature)))
  # Held-out QC cvRSD and D-ratio should drop substantially on strong shared drift
  expect_lt(diag$summary$median_cv_qc_rsd, diag$summary$median_raw_qc_rsd * 0.5)
  expect_lt(diag$summary$median_cv_d_ratio, diag$summary$median_raw_d_ratio * 0.6)

  # return_diagnostics = TRUE wraps both df_normalised and diagnostics
  invisible(capture.output(
    res_full <- suppressWarnings(
      normalise_SERRF(
        df = df_cv,
        target_cols = paste0("F", seq_len(8L)),
        is_qc = is_qc,
        strata_col = "batch",
        num_screen_SERRF = 5L,
        seed = 42,
        return_diagnostics = TRUE
      )
    )
  ))
  expect_named(res_full, c("df_normalised", "diagnostics"))
  expect_equal(dim(res_full$df_normalised), dim(df_cv))
  expect_equal(res_full$diagnostics$per_feature, diag$per_feature)

  # Validation error when < 3 QCs per stratum
  is_qc_two <- rep(c(TRUE, TRUE, rep(FALSE, 58L)), 2L)
  expect_error(
    evaluate_serrf_cvrsd(df_cv, paste0("F", 1:4), is_qc = is_qc_two, strata_col = "batch"),
    "at least 3 QC samples"
  )
})

test_that("seed = NULL draws from and advances the session random-number stream", {
  set.seed(2024)
  n <- 48L
  is_qc <- rep(c(TRUE, FALSE, FALSE, FALSE), length.out = n)
  mat <- matrix(stats::rlnorm(n * 6L, meanlog = 8, sdlog = 0.4), n, 6L)
  colnames(mat) <- paste0("f", seq_len(6L))
  df <- as.data.frame(mat)
  feats <- colnames(df)

  run <- function(seed) {
    out <- NULL
    invisible(capture.output(
      out <- suppressWarnings(normalise_SERRF(df, target_cols = feats, is_qc = is_qc, seed = seed))
    ))
    out
  }

  # Two unseeded calls in a row are different runs
  set.seed(11)
  first <- run(NULL)
  second <- run(NULL)
  expect_false(isTRUE(all.equal(first, second)))

  # The stream has moved on: the next draw differs from a fresh set.seed(11)
  after_calls <- stats::runif(1)
  set.seed(11)
  expect_false(identical(after_calls, stats::runif(1)))

  # An unseeded call is repeatable when the session seed is set first
  set.seed(11)
  first_again <- run(NULL)
  expect_identical(first_again, first)

  # A numeric seed still leaves the session stream untouched
  set.seed(11)
  expected_u <- stats::runif(1)
  set.seed(11)
  invisible(run(5))
  expect_identical(stats::runif(1), expected_u)
})

test_that("evaluate_serrf_cvrsd with seed = NULL gives different folds on repeated calls", {
  set.seed(2025)
  n <- 60L
  is_qc <- rep(c(TRUE, FALSE, FALSE), length.out = n)
  mat <- matrix(stats::rlnorm(n * 5L, meanlog = 8, sdlog = 0.4), n, 5L)
  colnames(mat) <- paste0("f", seq_len(5L))
  df <- as.data.frame(mat)

  set.seed(3)
  cv_first <- evaluate_serrf_cvrsd(df, target_cols = colnames(df), is_qc = is_qc, n_folds = 2L, seed = NULL)
  cv_second <- evaluate_serrf_cvrsd(df, target_cols = colnames(df), is_qc = is_qc, n_folds = 2L, seed = NULL)
  expect_false(isTRUE(all.equal(cv_first$per_feature$cv_qc_rsd, cv_second$per_feature$cv_qc_rsd)))

  set.seed(3)
  cv_first_again <- evaluate_serrf_cvrsd(df, target_cols = colnames(df), is_qc = is_qc, n_folds = 2L, seed = NULL)
  expect_identical(cv_first_again, cv_first)
})

test_that("a named feature_group that does not cover every feature gives a warning", {
  set.seed(77)
  n <- 48L
  is_qc <- rep(c(TRUE, FALSE, FALSE, FALSE), length.out = n)
  mat <- matrix(stats::rlnorm(n * 6L, meanlog = 8, sdlog = 0.4), n, 6L)
  colnames(mat) <- paste0("f", seq_len(6L))
  df <- as.data.frame(mat)
  feats <- colnames(df)

  run <- function(group, ...) {
    res <- NULL
    invisible(capture.output(
      res <- collect_warnings(normalise_SERRF(df, target_cols = feats, is_qc = is_qc, feature_group = group, ...))
    ))
    res
  }
  group_warnings <- function(res) grep("`feature_group` has no entry", res$warnings, value = TRUE)

  # Full coverage, named or unnamed: no warning about groups
  full <- stats::setNames(c("a", "a", "b", "b", "c", "c"), feats)
  expect_length(group_warnings(run(full)), 0L)
  expect_length(group_warnings(run(unname(full))), 0L)

  # Intentionally ungrouped features are given as NA, with no warning
  with_na <- full
  with_na[c("f5", "f6")] <- NA
  expect_length(group_warnings(run(with_na)), 0L)

  # Partial coverage: one warning naming the missing features
  partial <- run(full[c("f1", "f2", "f3")])
  expect_length(group_warnings(partial), 1L)
  expect_match(group_warnings(partial), "no entry for 3 of 6 target feature\\(s\\): f4, f5, f6")
  expect_match(group_warnings(partial), "treated as ungrouped")
  # The features that are covered are still grouped, so the result matches full
  # coverage with the others set to NA
  full_na <- full
  full_na[c("f4", "f5", "f6")] <- NA
  expect_identical(partial$value, run(full_na)$value)

  # No name matches at all
  wrong <- stats::setNames(as.character(full), paste0("x", seq_len(6L)))
  none <- run(wrong)
  expect_length(group_warnings(none), 1L)
  expect_match(group_warnings(none), "None of its names match `target_cols`")

  # With return_diagnostics = TRUE the warning is not repeated
  diag <- run(full[c("f1", "f2", "f3")], return_diagnostics = TRUE)
  expect_length(group_warnings(diag), 1L)

  # evaluate_serrf_cvrsd() reports it too
  expect_warning(
    evaluate_serrf_cvrsd(df, target_cols = feats, is_qc = is_qc, feature_group = full[c("f1", "f2", "f3")], n_folds = 2L),
    "`feature_group` has no entry for 3 of 6"
  )
})
