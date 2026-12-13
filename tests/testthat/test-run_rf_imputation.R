generate_test_df <- function(n = 40, na_frac = 0.1) {
  set.seed(123)

  # Generate values between -4 and 4
  df <- data.frame(
    A = runif(n, min = -1, max = 1),
    B = runif(n, min = -1, max = 1),
    C = runif(n, min = -1, max = 1),
    D = runif(n, min = -1, max = 1),
    E = runif(n, min = -1, max = 1),
    F = runif(n, min = -1, max = 1),
    G = sample(letters, n, replace = TRUE) # non-numeric
  )
  rownames(df) <- paste0("sample_", seq_len(n))

  # Track NA positions for validation
  na_positions <- list()

  # Add missing values randomly in numeric columns
  na_count <- round(n * na_frac)
  for (col in c("A", "B", "C", "D", "E", "F")) {
    idx <- sample(seq_len(n), na_count)
    df[[col]][idx] <- NA
    na_positions[[col]] <- idx
  }

  return(list(
    df = df,
    na_positions = na_positions
  ))
}

test_that("run_rf_imputation returns correct structure and dimensions", {
    df <- generate_test_df(n = 40, na_frac = 0.3)$df
    result <- run_rf_imputation(df, target_cols = c("A", "B", "C", "D"), control_RF = list(parallelize = "no", ntree = 10, maxiter = 2))

    expect_type(result, "list")
    expect_named(result, c("imputed", "oob", "oob_mse"))
    expect_s3_class(result$imputed, "data.frame")
    expect_equal(dim(result$imputed), dim(df[, c("A", "B", "C", "D")]))
    expect_true(all(names(result$oob) %in% c("A", "B", "C", "D")))

    # oob is the raw per-feature MSE (oob_mse) normalised by the observed variance
    cols <- c("A", "B", "C", "D")
    expect_named(result$oob_mse, cols)
    obs_var <- vapply(df[, cols], stats::var, numeric(1), na.rm = TRUE)
    expect_equal(unname(result$oob), unname(sqrt(result$oob_mse / obs_var)))
})



test_that("switches to sequential mode when parallelize = \"no\"", {
    df <- generate_test_df(n = 40, na_frac = 0.3)$df

    expect_message(
        run_rf_imputation(df, target_cols = c("A", "B", "C", "D"), control_RF = list(parallelize = "no", ntree = 10, maxiter = 2, n_cores = 5)),
        "Running missForest::missForest in sequential mode"
    )
})


test_that("switches to sequential mode when n_cores <= 1", {
    df <- generate_test_df(n = 40, na_frac = 0.3)$df

    expect_message(
        run_rf_imputation(df, target_cols = c("A", "B", "C", "D"), control_RF = list(parallelize = "no", ntree = 10, maxiter = 2)),
        "Running missForest::missForest in sequential mode"
    )
})

test_that("returns NA for OOB when not available", {
    mock_missForest <- function(xmis, maxiter = 10, ntree = 100, variablewise = FALSE,
                                verbose = FALSE, mtry = 1, parallelize = "no", ...) {
        list(ximp = data.frame(a = 1:2, b = 3:4), OOBerror = NULL)
    }
    testthat::with_mocked_bindings(
        missForest = mock_missForest,
        .package = "missForest",
        {
            df <- data.frame(a = c(NA, 2), b = c(3, NA))
            expect_warning(
                result <- run_rf_imputation(df, c("a", "b")),
                "No valid OOBError returned from missForest"
            )
            expect_true(all(is.na(result$oob)))
        }
    )
})

test_that("run_rf_imputation defaults n_cores to 1 and handles n_cores = NA_integer_ safely", {
    df <- generate_test_df(n = 20, na_frac = 0.2)$df
    # Asking for parallel execution without n_cores warns and runs sequentially
    expect_warning(
        expect_message(
            res_default <- run_rf_imputation(
                df,
                target_cols = c("A", "B", "C"),
                control_RF = list(parallelize = "variables", ntree = 10, maxiter = 1, verbose = FALSE)
            ),
            "sequential mode"
        ),
        "`parallelize = \"variables\"` was requested but `n_cores` is not set"
    )
    expect_false(anyNA(res_default$imputed))

    # The same applies when n_cores is given as 1
    expect_warning(
        suppressMessages(run_rf_imputation(
            df,
            target_cols = c("A", "B", "C"),
            control_RF = list(parallelize = "forests", n_cores = 1, ntree = 10, maxiter = 1, verbose = FALSE)
        )),
        "`parallelize = \"forests\"` was requested"
    )

    # A default (sequential) call stays quiet
    expect_no_warning(
        suppressMessages(run_rf_imputation(
            df,
            target_cols = c("A", "B", "C"),
            control_RF = list(ntree = 10, maxiter = 1, verbose = FALSE)
        ))
    )

    expect_message(
        res_na <- run_rf_imputation(
            df,
            target_cols = c("A", "B", "C"),
            control_RF = list(n_cores = NA_integer_, ntree = 10, maxiter = 1, verbose = FALSE)
        ),
        "sequential mode"
    )
    expect_false(anyNA(res_na$imputed))
})

test_that("run_rf_imputation returns scale-invariant per-feature NRMSE and handles matrix OOBerror", {
    mock_missForest <- function(xmis, maxiter = 10, ntree = 100, variablewise = FALSE,
                                verbose = FALSE, mtry = 1, parallelize = "no", ...) {
        list(
            ximp = data.frame(a = 1:4, b = 4:7),
            OOBerror = matrix(c(0.2, 0.1, 0.3, 0.05), nrow = 2)
        )
    }
    testthat::with_mocked_bindings(
        missForest = mock_missForest,
        .package = "missForest",
        {
            df <- data.frame(a = c(NA, 2, 3, 4), b = c(4, NA, 6, 7))
            res <- run_rf_imputation(df, c("a", "b"))
            expect_true(is.numeric(res$oob))
            expect_false(is.list(res$oob))
            expect_named(res$oob, c("a", "b"))
            expected_nrmse <- sqrt(c(0.1, 0.05) / c(stats::var(df$a, na.rm = TRUE), stats::var(df$b, na.rm = TRUE)))
            expect_equal(unname(res$oob), expected_nrmse)
        }
    )

    # Verify scale invariance on real missForest run (1x vs 1e4x scaling)
    set.seed(77)
    x <- rnorm(60, 10, 2)
    df1 <- data.frame(
        f1 = x + rnorm(60, 0, 0.2),
        f2 = 2 * x + rnorm(60, 0, 0.2),
        f3 = -1.5 * x + rnorm(60, 0, 0.2),
        f4 = rnorm(60, 5, 1)
    )
    df1$f1[1:4] <- NA
    df1$f4[5:8] <- NA
    df_scaled <- df1 * 1e4

    set.seed(1)
    r1 <- suppressMessages(run_rf_imputation(df1, colnames(df1), control_RF = list(ntree = 50, maxiter = 3, verbose = FALSE)))
    set.seed(1)
    r2 <- suppressMessages(run_rf_imputation(df_scaled, colnames(df_scaled), control_RF = list(ntree = 50, maxiter = 3, verbose = FALSE)))

    expect_equal(unname(r1$oob), unname(r2$oob), tolerance = 0.05)
    expect_lt(r1$oob[["f1"]], 0.5)
    expect_gt(r1$oob[["f4"]], 0.5)
})

test_that("run_rf_imputation cleans up parallel cluster via on.exit when missForest errors", {
    before_conns <- nrow(showConnections())
    mock_missForest_err <- function(xmis, maxiter = 10, ntree = 100, variablewise = FALSE,
                                    verbose = FALSE, mtry = 1, parallelize = "no", ...) {
        stop("simulated missForest failure")
    }
    testthat::with_mocked_bindings(
        missForest = mock_missForest_err,
        .package = "missForest",
        {
            df <- data.frame(a = c(NA, 2, 3, 4), b = c(4, NA, 6, 7))
            expect_error(
                run_rf_imputation(df, c("a", "b"), control_RF = list(parallelize = "variables", n_cores = 2)),
                "simulated missForest failure"
            )
        }
    )
    expect_equal(nrow(showConnections()), before_conns)
    expect_identical(foreach::getDoParName(), "doSEQ")
})
