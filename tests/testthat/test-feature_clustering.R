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

test_that("fit_subset freezes clustering on controls only and apply_feature_clusters projects without leakage", {
    skip_if_not_installed("FactoMineR")
    skip_if_not_installed("ClustOfVar")

    set.seed(2026)
    n_ctrl <- 40L
    n_case <- 40L
    n_tot <- n_ctrl + n_case
    z <- rnorm(n_tot)
    df <- data.frame(
        sample_id = sprintf("S_%02d", seq_len(n_tot)),
        case_status = c(rep(0L, n_ctrl), rep(1L, n_case)),
        # Size-3 RT cluster around RT = 1.00 (first two correlated, third distinct)
        `100.1@1.00` = 10 + z + rnorm(n_tot, 0, 0.05),
        `101.1@1.01` = 10 + 1.5 * z + rnorm(n_tot, 0, 0.05),
        `102.1@1.02` = rnorm(n_tot, 8, 1),
        # Size-2 RT cluster around RT = 3.00 (strongly correlated)
        `200.2@3.00` = 9 + z + rnorm(n_tot, 0, 0.05),
        `201.2@3.01` = 9 + 2 * z + rnorm(n_tot, 0, 0.05),
        # Singleton at RT = 6.00
        `300.3@6.00` = rnorm(n_tot, 12, 1),
        check.names = FALSE,
        stringsAsFactors = FALSE
    )

    # Fit strictly on controls (case_status == 0), projecting onto all 80 rows
    res_ctrl <- cluster_features_by_retention_time(
        df = df,
        target_cols = "@",
        rt_height = 0.07,
        method = "correlations",
        fit_subset = (df$case_status == 0L)
    )
    expect_s3_class(res_ctrl$cluster_model, "omics_feature_cluster_model")
    expect_equal(nrow(res_ctrl$clustered_df), n_tot)

    # Perturbing ONLY case rows must NOT alter the frozen cluster_model OR control scores (zero leakage!)
    df_perturbed <- df
    case_idx <- df$case_status == 1L
    df_perturbed[case_idx, "100.1@1.00"] <- df_perturbed[case_idx, "100.1@1.00"] + 50
    df_perturbed[case_idx, "101.1@1.01"] <- df_perturbed[case_idx, "101.1@1.01"] - 50
    res_pert <- cluster_features_by_retention_time(
        df = df_perturbed,
        target_cols = "@",
        rt_height = 0.07,
        method = "correlations",
        fit_subset = (df_perturbed$case_status == 0L)
    )
    expect_equal(res_ctrl$cluster_model, res_pert$cluster_model)
    expect_equal(
        res_ctrl$clustered_df[df$case_status == 0L, ],
        res_pert$clustered_df[df$case_status == 0L, ]
    )

    # apply_feature_clusters() reproduces res_ctrl$clustered_df identically and projects new data
    applied_full <- apply_feature_clusters(df, res_ctrl$cluster_model)
    expect_equal(applied_full, res_ctrl$clustered_df)

    df_new <- df[1:10, , drop = FALSE]
    applied_new <- apply_feature_clusters(df_new, res_ctrl$cluster_model)
    expect_equal(applied_new, res_ctrl$clustered_df[1:10, , drop = FALSE])

    # QC rows with NA case_status in fit_subset are ignored cleanly while non-QC NAs still error
    df_with_qc <- rbind(df[1:4, ], df)
    df_with_qc$case_status[1:4] <- NA_integer_
    is_qc_vec <- c(rep(TRUE, 4L), rep(FALSE, n_tot))
    res_with_qc <- cluster_features_by_retention_time(
        df = df_with_qc,
        target_cols = "@",
        is_qc = is_qc_vec,
        rt_height = 0.07,
        method = "correlations",
        fit_subset = (df_with_qc$case_status == 0L)
    )
    expect_equal(res_with_qc$cluster_model, res_ctrl$cluster_model)

    # Validation guards
    bad_fit <- rep(TRUE, n_tot); bad_fit[5] <- NA
    expect_error(
        cluster_features_by_retention_time(df, target_cols = "@", fit_subset = bad_fit),
        "no missing values among non-QC rows"
    )
    expect_error(
        cluster_features_by_retention_time(df, target_cols = "@", fit_subset = rep(FALSE, n_tot)),
        "At least 3 non-QC rows"
    )
    expect_error(
        apply_feature_clusters(df[, -3, drop = FALSE], res_ctrl$cluster_model),
        "missing required feature column"
    )
})

test_that("method = 'weighted_mean' computes SpecData intensity-weighted means on raw and log1p data with fit_subset", {
    set.seed(515)
    n <- 60L
    z <- rnorm(n, 0, 0.4)
    # Raw intensities: parent ion ~10x more abundant than 13C isotope, co-eluting at RT 2.00 / 2.01
    raw_parent <- exp(10 + z)
    raw_iso <- exp(7.7 + z + rnorm(n, 0, 0.02))
    raw_other <- exp(8.5 + rnorm(n, 0, 0.5))

    df_log <- data.frame(
        case_status = rep(c(0L, 1L), each = 30L),
        `200.1@2.00` = log1p(raw_parent),
        `201.1@2.01` = log1p(raw_iso),
        `350.5@5.00` = log1p(raw_other),
        check.names = FALSE
    )

    res_wm <- cluster_features_by_retention_time(
        df = df_log,
        target_cols = "@",
        rt_height = 0.07,
        method = "weighted_mean",
        corr_thresh = 0.75,
        is_log = TRUE,
        fit_subset = (df_log$case_status == 0L)
    )

    expect_setequal(names(res_wm$clustered_df), c("case_status", "SpecFeat@1", "350.5@5.00"))
    expect_equal(res_wm$representatives_map$`SpecFeat@1`, c("200.1@2.00", "201.1@2.01"))

    # Weights derived on controls via expm1 give ~90% weight to 10x stronger parent ion
    comp1 <- res_wm$cluster_model$components[[1L]]
    expect_equal(sum(comp1$weights), 1, tolerance = 1e-12)
    expect_gt(comp1$weights[1], 0.85)
    # Output stays directly on log1p scale between parent and isotope
    expect_true(all(res_wm$clustered_df$`SpecFeat@1` >= pmin(df_log$`200.1@2.00`, df_log$`201.1@2.01`) - 1e-8))
    expect_true(all(res_wm$clustered_df$`SpecFeat@1` <= pmax(df_log$`200.1@2.00`, df_log$`201.1@2.01`) + 1e-8))

    # Explicit feature_weights overrides is_log and projects cleanly via apply_feature_clusters()
    fw <- c(`200.1@2.00` = 3, `201.1@2.01` = 1, `350.5@5.00` = 1)
    res_fw <- cluster_features_by_retention_time(
        df = df_log,
        target_cols = "@",
        rt_height = 0.07,
        method = "weighted_mean",
        corr_thresh = 0.75,
        feature_weights = fw
    )
    expected_spec <- 0.75 * df_log$`200.1@2.00` + 0.25 * df_log$`201.1@2.01`
    expect_equal(res_fw$clustered_df$`SpecFeat@1`, expected_spec, tolerance = 1e-12)
    expect_equal(apply_feature_clusters(df_log, res_fw$cluster_model), res_fw$clustered_df)
})
