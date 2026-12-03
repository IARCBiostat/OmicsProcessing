test_that("process_data resets LABEL_outlier when outlier detection is skipped due to NAs", {
  df_pna <- data.frame(ID = paste0("S", 1:8), f1 = c(NA, 2:8), f2 = 11:18)
  capture.output(
    out <- process_data(df_pna, col_samples = "ID", outlier = TRUE)
  )
  expect_false("plot_samples_outlier" %in% names(out))
  expect_false("plot_samples_outlier_pc1_pc2" %in% names(out))
  expect_null(out$id_exclusions$id_samples_outlier)
})

test_that("process_data forwards scale_pca and supports outlier_before_transformation = TRUE", {
  set.seed(606)
  n <- 60
  # Mixed-scale data where S_01 is an extreme outlier in low-abundance features
  df <- data.frame(
    sample_id = sprintf("S_%02d", seq_len(n)),
    high1 = rnorm(n, 1e7, 2e6),
    high2 = rnorm(n, 1e7, 2e6)
  )
  for (j in 1:10) {
    df[[paste0("low", j)]] <- rnorm(n, 100, 10)
  }
  df[1, paste0("low", 1:10)] <- df[1, paste0("low", 1:10)] + 150

  capture.output(
    res_scaled <- process_data(df, col_samples = "sample_id", outlier = TRUE, scale_pca = TRUE)
  )
  capture.output(
    res_unscaled <- process_data(df, col_samples = "sample_id", outlier = TRUE, scale_pca = FALSE)
  )
  expect_true("S_01" %in% res_scaled$id_exclusions$id_samples_outlier)
  expect_false("S_01" %in% res_unscaled$id_exclusions$id_samples_outlier)

  # Single-feature catastrophic spike (1000x): InvRank compresses it to ~2.1 SD,
  # whereas outlier_before_transformation = TRUE catches it on raw scale.
  set.seed(707)
  n2 <- 80
  df_spike <- data.frame(sample_id = sprintf("M_%02d", seq_len(n2)))
  for (j in 1:8) {
    df_spike[[paste0("f", j)]] <- rnorm(n2, mean = 50, sd = 2)
  }
  df_spike$f1[1] <- 5000
  df_spike$f2[1] <- 5000

  capture.output(
    res_after <- process_data(
      df_spike,
      col_samples = "sample_id",
      transformation = TRUE,
      transformation_method = "InvRank",
      outlier = TRUE,
      outlier_before_transformation = FALSE
    )
  )
  capture.output(
    res_before <- process_data(
      df_spike,
      col_samples = "sample_id",
      transformation = TRUE,
      transformation_method = "InvRank",
      outlier = TRUE,
      outlier_before_transformation = TRUE
    )
  )
  expect_true("M_01" %in% res_before$id_exclusions$id_samples_outlier)
  expect_false("M_01" %in% res_after$id_exclusions$id_samples_outlier)
})

test_that("process_data forwards knn_k, lcmd_log_transform, and rf_n_cores to impute_data()", {
  set.seed(808)
  z <- rnorm(30)
  df_imp <- data.frame(
    sample_id = sprintf("S_%02d", 1:30),
    f1 = exp(10 + z),
    f2 = exp(10 + z + rnorm(30, 0, 0.05)),
    f3 = exp(10 + rnorm(30, 0, 1))
  )
  df_imp$f1[1:3] <- NA

  capture.output(
    res_knn <- process_data(
      df_imp,
      col_samples = "sample_id",
      imputation = TRUE,
      imputation_method = "KNN",
      knn_k = 2L
    )
  )
  expect_false(anyNA(res_knn$df_features))

  capture.output(
    res_lcmd <- process_data(
      df_imp,
      col_samples = "sample_id",
      imputation = TRUE,
      imputation_method = "LCMD",
      lcmd_log_transform = "always"
    )
  )
  expect_false(anyNA(res_lcmd$df_features))
  expect_true(all(res_lcmd$df_features$f1 > 0))

  expect_error(
    capture.output(
      process_data(
        df_imp,
        col_samples = "sample_id",
        imputation = TRUE,
        imputation_method = "RF",
        rf_n_cores = 0L
      )
    ),
    "`rf_n_cores` must be a single positive integer"
  )
  expect_error(
    process_data(df_imp, col_samples = "sample_id", scale_pca = NA),
    "`scale_pca` must be a single non-missing logical value"
  )
  expect_error(
    process_data(df_imp, col_samples = "sample_id", outlier_before_transformation = "yes"),
    "`outlier_before_transformation` must be a single non-missing logical value"
  )
})
