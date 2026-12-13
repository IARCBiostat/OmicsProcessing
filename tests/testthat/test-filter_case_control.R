test_that("filter_case_control retains valid 1:1 and 1:M sets and drops degenerate 0-case, 0-control, singleton, and NA sets when col_case_status is supplied", {
  meta_cc <- data.frame(
    sample_id = c(
      "S01", "S02",               # Set_1to1: 1 case, 1 ctrl (VALID)
      "S03", "S04", "S05",        # Set_1to2: 1 case, 2 ctrl (VALID)
      "S06", "S07",               # Set_0case_2ctrl: 0 cases, 2 ctrl (INVALID)
      "S08", "S09",               # Set_2case_0ctrl: 2 cases, 0 ctrl (INVALID)
      "S10",                      # Set_singleton: 0 cases, 1 ctrl (INVALID)
      "S11", "S12"                # NA match_set x2 (INVALID)
    ),
    match_set = c(
      "Set_1to1", "Set_1to1",
      "Set_1to2", "Set_1to2", "Set_1to2",
      "Set_0case_2ctrl", "Set_0case_2ctrl",
      "Set_2case_0ctrl", "Set_2case_0ctrl",
      "Set_singleton",
      NA_character_, NA_character_
    ),
    case_ctrl = c(1L, 0L, 1L, 0L, 0L, 0L, 0L, 1L, 1L, 0L, 1L, 0L),
    stringsAsFactors = FALSE
  )
  # Single-column feature df to also verify drop = FALSE preservation
  df_cc <- data.frame(f1 = seq_len(nrow(meta_cc)), row.names = meta_cc$sample_id)

  res <- filter_case_control(
    df = df_cc,
    df_meta_samples = meta_cc,
    col_case_control = "match_set",
    col_samples = "sample_id",
    col_case_status = "case_ctrl"
  )

  expect_s3_class(res$df, "data.frame")
  expect_identical(ncol(res$df), 1L)
  expect_identical(rownames(res$df), c("S01", "S02", "S03", "S04", "S05"))
  expect_identical(unique(res$df_meta_samples$match_set), c("Set_1to1", "Set_1to2"))
  expect_setequal(res$id_samples_casecontrol, c("S06", "S07", "S08", "S09", "S10", "S11", "S12"))
})

test_that("filter_case_control without col_case_status keeps 1:M sets, drops NA and singletons, and warns", {
  meta_cc <- data.frame(
    sample_id = paste0("s", 1:8),
    match_set = c(1, 1, 1, 2, 2, 3, NA, NA),
    case_ctrl = c(1, 0, 0, 0, 0, 1, 1, 0)
  )
  df_cc <- data.frame(f1 = seq_len(8), row.names = meta_cc$sample_id)

  expect_warning(
    res <- filter_case_control(
      df = df_cc,
      df_meta_samples = meta_cc,
      col_case_control = "match_set",
      col_samples = "sample_id"
    ),
    "col_case_status"
  )

  expect_s3_class(res$df, "data.frame")
  expect_identical(unique(res$df_meta_samples$match_set), c(1, 2))
  expect_setequal(res$id_samples_casecontrol, c("s6", "s7", "s8"))
})

test_that("process_data intersects superset data_meta_samples with data before matched-set filtering", {
  df_sub <- data.frame(sample_id = c("A1", "B1", "B2"), F1 = c(1, 2, 3), F2 = c(4, 5, 6))
  meta_sup <- data.frame(
    sample_id = c("A1", "A2", "B1", "B2"), # A2 is absent from df_sub
    match_set = c("P1", "P1", "P2", "P2"),
    case_status = c(1L, 0L, 1L, 0L)
  )

  res <- process_data(
    data = df_sub,
    data_meta_samples = meta_sup,
    col_samples = "sample_id",
    case_control = TRUE,
    col_case_control = "match_set",
    col_case_status = "case_status"
  )

  expect_identical(res$df_features$sample_id, c("B1", "B2"))
  expect_identical(res$df_meta_samples$sample_id, c("B1", "B2"))
  expect_identical(res$id_exclusions$id_samples_casecontrol, "A1")
})
