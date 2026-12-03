test_that("requires exactly one of height or k", {
    expect_error(
        cluster_hierarchical(c(1, 2, 3)),
        "Supply exactly one of `height` or `k`\\."
    )
    expect_error(
        cluster_hierarchical(c(1, 2, 3), height = 1, k = 2),
        "Supply only one of `height` or `k`\\."
    )
})

test_that("clusters numeric vector with a height cut", {
    vec <- c(1, 1.1, 5, 5.2)
    res <- cluster_hierarchical(vec, height = 0.3)
    expect_equal(unname(res), c(1L, 1L, 2L, 2L))
})

test_that("clusters matrix input into k groups", {
    mat <- cbind(
        a = c(1, 1.1, 5, 5.2),
        b = c(10, 11, 30, 31)
    )
    res <- cluster_hierarchical(mat, k = 2)

    expect_equal(unname(res), c(1L, 1L, 2L, 2L))
})

test_that("correlation-based path produces synthetic feature for RT cluster", {
    skip_if_not_installed("FactoMineR")
    skip_if_not_installed("ClustOfVar")

    set.seed(42)
    f1 <- rnorm(20)
    f2 <- f1 + rnorm(20, sd = 0.01)  # highly correlated, close RTs
    f3 <- rnorm(20)                  # different RT cluster

    df <- data.frame(
        `100@150` = f1,
        `100@151` = f2,
        `101@200` = f3,
        check.names = FALSE
    )

    res <- cluster_features_by_retention_time(
        df = df,
        target_cols = c("100@150", "100@151", "101@200"),
        rt_height = 1,  # group first two together
        method = "correlations",
        cut_height = 0.2,
        corr_thresh = 0.5
    )

    expect_setequal(names(res$clustered_df), c("SynthFeat@1", "101@200"))
    expect_equal(res$representatives_map$`SynthFeat@1`, c("100@150", "100@151"))
    expect_gt(cor(res$clustered_df$`SynthFeat@1`, df$`100@150`), 0)
})

test_that("cluster_features_by_retention_time defaults work, handles n=1, validates is_qc & duplicate scores", {
    set.seed(10)
    f1 <- rnorm(25, 10, 1)
    df <- data.frame(
        `100@1.00` = f1,
        `101@1.02` = -f1 + rnorm(25, 0, 0.01), # strongly anti-correlated (r ~ -1)
        `200@5.00` = rnorm(25, 8, 1),
        check.names = FALSE
    )

    # Default cut_height = 0.26 and corr_thresh = 0.75 run cleanly without NULL crash
    res_def <- cluster_features_by_retention_time(df, target_cols = "@")
    expect_setequal(names(res_def$clustered_df), c("SynthFeat@1", "200@5.00"))
    expect_equal(res_def$representatives_map$`SynthFeat@1`, c("100@1.00", "101@1.02"))

    # Anti-correlated pair (r ~ -1) is also collapsed by method = "scores" (abs(pair_cor) >= corr_thresh)
    sc <- c(`100@1.00` = 0.2, `101@1.02` = 0.9, `200@5.00` = 0.5)
    res_sc <- cluster_features_by_retention_time(df, target_cols = "@", method = "scores", scores = sc)
    expect_setequal(names(res_sc$clustered_df), c("101@1.02", "200@5.00"))
    expect_equal(res_sc$representatives_map$`101@1.02`, c("100@1.00", "101@1.02"))

    # Single feature (n == 1) works without hclust crash
    res_one <- cluster_features_by_retention_time(df[, "100@1.00", drop = FALSE], target_cols = "100@1.00")
    expect_identical(names(res_one$clustered_df), "100@1.00")

    # Duplicate score names with same length as target_cols must error
    dup_sc <- c(`100@1.00` = 0.2, `100@1.00` = 0.8, `200@5.00` = 0.5)
    expect_error(
        cluster_features_by_retention_time(df, target_cols = "@", method = "scores", scores = dup_sc),
        "duplicate names"
    )

    # NA in is_qc must error
    bad_qc <- rep(FALSE, nrow(df)); bad_qc[1] <- NA
    expect_error(
        cluster_features_by_retention_time(df, target_cols = "@", is_qc = bad_qc),
        "no missing values"
    )
})
