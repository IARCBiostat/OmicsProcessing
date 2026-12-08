test_that("process_data(save = TRUE) writes outputs inside file.path() directories without trailing slash", {
  set.seed(821)
  df_in <- data.frame(
    sample_id = paste0("s", 1:40),
    f1 = stats::rnorm(40, 50, 10),
    f2 = stats::rnorm(40, 20, 5),
    f3 = stats::rnorm(40, 10, 2)
  )
  df_in[1, -1] <- 500

  td <- tempfile("omics_save_test_")
  out_dir <- file.path(td, "processed")
  outl_dir <- file.path(td, "outliers")
  dir.create(out_dir, recursive = TRUE)
  dir.create(outl_dir, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  invisible(capture.output(
    res <- process_data(
      data = df_in,
      col_samples = "sample_id",
      outlier = TRUE,
      save = TRUE,
      path_out = out_dir,
      path_outliers = outl_dir
    )
  ))

  expect_length(list.files(td, pattern = "\\.(rda|tiff)$"), 0L)
  expect_length(list.files(out_dir, pattern = "^data-features_.+\\.rda$"), 1L)
  expect_length(list.files(outl_dir, pattern = "^id-exclusions_.+\\.rda$"), 1L)
  expect_length(list.files(outl_dir, pattern = "^plot-outliers_.+\\.tiff$"), 1L)
  expect_length(list.files(outl_dir, pattern = "^plot-outliers-pc1-pc2_.+\\.tiff$"), 1L)
})

test_that("process_data(save = TRUE) supports trailing slashes, defaults path_outliers to path_out, and creates missing dirs", {
  df_in <- data.frame(sample_id = paste0("s", 1:10), f1 = 1:10, f2 = 11:20)

  td <- tempfile("omics_save_opts_")
  new_dir <- file.path(td, "nested", "out")
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # path_outliers = NULL should default to path_out (not CWD) and create nested dir
  invisible(capture.output(
    res2 <- process_data(
      data = df_in,
      col_samples = "sample_id",
      save = TRUE,
      path_out = paste0(new_dir, "/"),
      path_outliers = NULL
    )
  ))

  expect_true(dir.exists(new_dir))
  expect_length(list.files(new_dir, pattern = "^data-features_.+\\.rda$"), 1L)
  expect_length(list.files(new_dir, pattern = "^id-exclusions_.+\\.rda$"), 1L)

  expect_error(
    process_data(data = df_in, col_samples = "sample_id", save = TRUE, path_out = NULL),
    "path_out"
  )
})
