test_that("impute_data('RF') defaults to sequential 1-core execution and cleans up workers on error", {
  expect_identical(formals(impute_data)$rf_n_cores, 1L)

  set.seed(10)
  df <- data.frame(
    f1 = c(10, 20, NA, 40, 50, 60, 70, 80),
    f2 = c(11, 21, 31, NA, 51, 61, 71, 81),
    row.names = paste0("S", 1:8)
  )

  before_conns <- nrow(showConnections())
  suppressMessages(capture.output(
    out <- impute_data(df, imputation_method = "RF")
  ))
  expect_false(anyNA(out))
  expect_identical(rownames(out), rownames(df))
  expect_identical(colnames(out), colnames(df))
  expect_equal(nrow(showConnections()), before_conns)

  # Parallel RF error still cleans up cluster via run_rf_imputation() on.exit()
  mock_missForest_err <- function(xmis, maxiter = 10, ntree = 100, variablewise = FALSE,
                                  verbose = FALSE, mtry = 1, parallelize = "no", ...) {
    stop("simulated RF crash")
  }
  testthat::with_mocked_bindings(
    missForest = mock_missForest_err,
    .package = "missForest",
    {
      expect_error(
        suppressMessages(capture.output(
          impute_data(df, imputation_method = "RF", rf_n_cores = 2L)
        )),
        "simulated RF crash"
      )
    }
  )
  expect_equal(nrow(showConnections()), before_conns)
  expect_identical(foreach::getDoParName(), "doSEQ")

  expect_error(
    impute_data(df, imputation_method = "RF", rf_n_cores = 0),
    "`rf_n_cores` must be a single positive integer"
  )
})

test_that("impute_data('1/5th') guards all-NA columns and warns on non-positive values", {
  df <- data.frame(
    pos = c(5, NA, 15, 25),
    all_na = c(NA_real_, NA_real_, NA_real_, NA_real_),
    row.names = paste0("R", 1:4)
  )
  expect_warning(
    capture.output(out <- impute_data(df, imputation_method = "1/5th")),
    "skipped entirely missing column\\(s\\): all_na"
  )
  expect_equal(out$pos, c(5, 1, 15, 25))
  expect_true(all(is.na(out$all_na)))
  expect_identical(rownames(out), rownames(df))

  df_neg <- data.frame(npx = c(-5, -2, NA, 3), row.names = paste0("N", 1:4))
  expect_warning(
    capture.output(impute_data(df_neg, imputation_method = "1/5th")),
    "non-positive values \\(<= 0\\) in column\\(s\\): npx"
  )
})
