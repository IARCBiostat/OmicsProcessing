test_that("outlier_pca_lof flags outliers by shape (Outlier-only legend) and returns PC1-PC2 plot", {
  set.seed(42)
  n <- 50
  p <- 12
  mat <- matrix(rnorm(n * p), nrow = n, ncol = p)
  colnames(mat) <- paste0("F", seq_len(p))
  rownames(mat) <- sprintf("SAMPLE_%03d", seq_len(n))
  mat[5, ] <- mat[5, ] + 6
  mat[22, ] <- mat[22, ] - 6
  df <- as.data.frame(mat)

  res <- outlier_pca_lof(df, return_ggplot = TRUE, verbose = FALSE)

  expect_named(
    res,
    c("df", "plot_samples_outlier", "plot_samples_outlier_pc1_pc2", "id_samples_outlier")
  )
  expect_true(all(c("SAMPLE_005", "SAMPLE_022") %in% res$id_samples_outlier))
  expect_s3_class(res$plot_samples_outlier, "ggmatrix")
  expect_s3_class(res$plot_samples_outlier_pc1_pc2, "ggplot")

  # Verify standalone PC1 vs PC2 shape scale has no title and only "Outlier" in breaks
  shape_scale_pc12 <- res$plot_samples_outlier_pc1_pc2$scales$get_scales("shape")
  expect_false(is.null(shape_scale_pc12))
  expect_null(shape_scale_pc12$name)
  expect_identical(shape_scale_pc12$breaks, "Outlier")

  # Verify both plots build cleanly without errors (use null device to avoid Rplots.pdf)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(ggplot2::ggplot_build(res$plot_samples_outlier_pc1_pc2))
  expect_no_error(GGally::ggmatrix_gtable(res$plot_samples_outlier))
})

test_that("outlier_pca_lof handles zero outliers cleanly with return_ggplot = TRUE", {
  set.seed(123)
  mat <- matrix(rnorm(50 * 12), nrow = 50, ncol = 12)
  colnames(mat) <- paste0("F", 1:12)
  rownames(mat) <- sprintf("CLEAN_%03d", 1:50)
  df <- as.data.frame(mat)

  res <- outlier_pca_lof(df, return_ggplot = TRUE, verbose = FALSE)

  expect_length(res$id_samples_outlier, 0L)
  expect_s3_class(res$plot_samples_outlier, "ggmatrix")
  expect_s3_class(res$plot_samples_outlier_pc1_pc2, "ggplot")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(ggplot2::ggplot_build(res$plot_samples_outlier_pc1_pc2))
  expect_no_error(GGally::ggmatrix_gtable(res$plot_samples_outlier))
})

test_that("outlier_pca_lof returns NULL plots when return_ggplot = FALSE or NAs are present", {
  set.seed(7)
  mat <- matrix(rnorm(40 * 10), nrow = 40, ncol = 10)
  colnames(mat) <- paste0("F", 1:10)
  rownames(mat) <- sprintf("S_%02d", 1:40)
  df <- as.data.frame(mat)

  res_no_plot <- outlier_pca_lof(df, return_ggplot = FALSE, verbose = FALSE)
  expect_null(res_no_plot$plot_samples_outlier)
  expect_null(res_no_plot$plot_samples_outlier_pc1_pc2)

  df_na <- df
  df_na[1, 1] <- NA
  res_na <- outlier_pca_lof(df_na, return_ggplot = TRUE, verbose = FALSE)
  expect_null(res_na$plot_samples_outlier)
  expect_null(res_na$plot_samples_outlier_pc1_pc2)
  expect_null(res_na$id_samples_outlier)
})

test_that("outlier_pca_lof works with fewer than 10 features (>= 2) when return_ggplot = TRUE", {
  set.seed(99)
  mat <- matrix(rnorm(40 * 5), nrow = 40, ncol = 5)
  colnames(mat) <- paste0("M", 1:5)
  rownames(mat) <- sprintf("S_%02d", 1:40)
  mat[10, ] <- mat[10, ] + 7
  df <- as.data.frame(mat)

  res <- outlier_pca_lof(df, return_ggplot = TRUE, verbose = FALSE)
  expect_s3_class(res$plot_samples_outlier, "ggmatrix")
  expect_s3_class(res$plot_samples_outlier_pc1_pc2, "ggplot")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(ggplot2::ggplot_build(res$plot_samples_outlier_pc1_pc2))
  expect_no_error(GGally::ggmatrix_gtable(res$plot_samples_outlier))
})

test_that("remove_outliers returns per-stratum plot_samples_outlier_pc1_pc2 when return_ggplots = TRUE", {
  set.seed(42)
  n <- 80
  p <- 10
  mat <- matrix(rnorm(n * p), nrow = n, ncol = p)
  colnames(mat) <- paste0("F", seq_len(p))
  df <- as.data.frame(mat)
  df$batch <- rep(c("B1", "B2"), each = n / 2)
  rownames(df) <- sprintf("S_%02d", seq_len(n))
  df[3, 1:p] <- df[3, 1:p] + 7

  res <- remove_outliers(
    df = df,
    target_cols = paste0("F", seq_len(p)),
    strata = "batch",
    impute_method = NULL,
    return_ggplots = TRUE
  )

  expect_true("plot_samples_outlier_pc1_pc2" %in% names(res))
  expect_named(res$plot_samples_outlier, c("B1", "B2"))
  expect_named(res$plot_samples_outlier_pc1_pc2, c("B1", "B2"))
  expect_s3_class(res$plot_samples_outlier$B1, "ggmatrix")
  expect_s3_class(res$plot_samples_outlier_pc1_pc2$B1, "ggplot")

  res_off <- remove_outliers(
    df = df,
    target_cols = paste0("F", seq_len(p)),
    strata = "batch",
    impute_method = NULL,
    return_ggplots = FALSE
  )
  expect_null(res_off$plot_samples_outlier)
  expect_null(res_off$plot_samples_outlier_pc1_pc2)
})

test_that("process_data returns plot_samples_outlier_pc1_pc2 when outlier = TRUE", {
  set.seed(42)
  n <- 50
  p <- 12
  mat <- matrix(rnorm(n * p), nrow = n, ncol = p)
  colnames(mat) <- paste0("F", seq_len(p))
  df <- cbind(data.frame(ID_sample = sprintf("S_%03d", seq_len(n))), as.data.frame(mat))
  df[5, -1] <- df[5, -1] + 6

  res <- process_data(
    data = df,
    col_samples = "ID_sample",
    outlier = TRUE
  )

  expect_true("plot_samples_outlier" %in% names(res))
  expect_true("plot_samples_outlier_pc1_pc2" %in% names(res))
  expect_s3_class(res$plot_samples_outlier, "ggmatrix")
  expect_s3_class(res$plot_samples_outlier_pc1_pc2, "ggplot")
})

test_that("outlier_pca_lof defaults to scale_pca = TRUE and detects outliers across mixed-scale features", {
  expect_true(isTRUE(formals(outlier_pca_lof)$scale_pca))

  set.seed(101)
  n <- 60
  # Two high-intensity features (1e7 scale) + 10 low-intensity features (1e2 scale)
  df <- data.frame(
    high1 = rnorm(n, mean = 1e7, sd = 2e6),
    high2 = rnorm(n, mean = 1e7, sd = 2e6)
  )
  for (j in seq_len(10)) {
    df[[paste0("low", j)]] <- rnorm(n, mean = 100, sd = 10)
  }
  rownames(df) <- sprintf("S_%02d", seq_len(n))
  # Inject an extreme outlier only across the 10 low-intensity features (+12 SD)
  df[1, paste0("low", 1:10)] <- df[1, paste0("low", 1:10)] + 120

  res_scaled <- outlier_pca_lof(df, return_ggplot = FALSE, verbose = FALSE, scale_pca = TRUE)
  res_unscaled <- outlier_pca_lof(df, return_ggplot = FALSE, verbose = FALSE, scale_pca = FALSE)

  expect_true("S_01" %in% res_scaled$id_samples_outlier)
  expect_false("S_01" %in% res_unscaled$id_samples_outlier)
})

test_that("outlier_pca_lof drops zero-variance columns before scaled PCA with a warning", {
  set.seed(202)
  df <- data.frame(
    f1 = rnorm(50),
    f2 = rnorm(50),
    f3 = rnorm(50),
    const_col = rep(5, 50)
  )
  rownames(df) <- sprintf("S_%02d", 1:50)
  df[1, c("f1", "f2", "f3")] <- 20

  expect_warning(
    res <- outlier_pca_lof(df, return_ggplot = FALSE, verbose = FALSE, scale_pca = TRUE),
    "Zero-variance \\(constant\\) feature\\(s\\) excluded before scaled PCA: const_col"
  )
  expect_true("S_01" %in% res$id_samples_outlier)
  # Constant column is retained in the returned data frame
  expect_true("const_col" %in% colnames(res$df))

  # All-constant matrix skips cleanly with warnings
  df_all_const <- data.frame(a = rep(1, 10), b = rep(2, 10))
  rownames(df_all_const) <- sprintf("C_%02d", 1:10)
  warnings_seen <- character(0)
  res_const <- withCallingHandlers(
    outlier_pca_lof(df_all_const, return_ggplot = FALSE, verbose = FALSE, scale_pca = TRUE),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("No non-constant features available", warnings_seen)))
  expect_identical(nrow(res_const$df), 10L)
  expect_length(res_const$id_samples_outlier, 0L)
})

test_that("outlier_pca_lof handles small sample sizes (5 <= n <= 30) without LOF crash and skips n < 5", {
  set.seed(303)
  for (n in c(5L, 8L, 15L, 30L)) {
    mat <- matrix(rnorm(n * 4), nrow = n, ncol = 4)
    colnames(mat) <- paste0("F", 1:4)
    rownames(mat) <- sprintf("S_%02d", seq_len(n))
    mat[1, ] <- mat[1, ] + 12
    df_small <- as.data.frame(mat)
    expect_no_error(
      res <- outlier_pca_lof(df_small, return_ggplot = FALSE, verbose = FALSE)
    )
    if (n >= 6L) {
      expect_true("S_01" %in% res$id_samples_outlier)
    }
  }

  df_tiny <- data.frame(F1 = 1:4, F2 = 5:8, row.names = paste0("T", 1:4))
  expect_warning(
    res_tiny <- outlier_pca_lof(df_tiny, return_ggplot = FALSE, verbose = FALSE),
    "Fewer than 5 samples"
  )
  expect_identical(nrow(res_tiny$df), 4L)
  expect_length(res_tiny$id_samples_outlier, 0L)

  expect_error(
    outlier_pca_lof(df_tiny, scale_pca = NA),
    "`scale_pca` must be a single non-missing logical value"
  )
})

test_that("outlier_pca_lof rejects non-data-frame and non-numeric input", {
  set.seed(1)
  mat <- matrix(rnorm(40 * 5), nrow = 40, ncol = 5)
  rownames(mat) <- sprintf("S_%02d", 1:40)

  expect_error(
    outlier_pca_lof(mat, return_ggplot = FALSE, verbose = FALSE),
    "`df` must be a data frame"
  )

  df_chr <- as.data.frame(mat)
  df_chr$label <- "a"
  expect_error(
    outlier_pca_lof(df_chr, return_ggplot = FALSE, verbose = FALSE),
    "All columns must be numeric"
  )
})
