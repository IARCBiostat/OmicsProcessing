test_that("process_data save = TRUE uses file.path() and validates directories", {
  td <- tempfile("proc_save_test_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df_p <- data.frame(ID = paste0("S", 1:5), f1 = 1:5, f2 = 6:10)
  process_data(df_p, col_samples = "ID", save = TRUE, path_out = td, path_outliers = td)

  saved_files <- list.files(td)
  expect_true(any(grepl("^data-features_.*\\.rda$", saved_files)))
  expect_true(any(grepl("^id-exclusions_.*\\.rda$", saved_files)))

  expect_error(
    process_data(df_p, col_samples = "ID", save = TRUE, path_out = NULL, path_outliers = td),
    "path_out"
  )
  expect_error(
    process_data(df_p, col_samples = "ID", save = TRUE, path_out = td, path_outliers = NULL),
    "path_outliers"
  )
})

test_that("process_data resets LABEL_outlier when outlier detection is skipped due to NAs", {
  df_pna <- data.frame(ID = paste0("S", 1:5), f1 = c(NA, 2:5), f2 = 6:10)
  out <- process_data(df_pna, col_samples = "ID", outlier = TRUE)
  expect_false("plot_samples_outlier" %in% names(out))
  expect_false("plot_samples_outlier_pc1_pc2" %in% names(out))
})
