test_that("build_omics_synthetic('metabolomics') produces expected structure and matches example_metabolomics", {
  metab <- build_omics_synthetic("metabolomics", seed = 42)
  metab_default <- build_omics_synthetic(seed = 42)

  expect_identical(metab, metab_default)
  expect_s3_class(metab, "data.frame")
  expect_identical(dim(metab), c(216L, 41L))
  expect_identical(rownames(metab), as.character(seq_len(216L)))

  meta_cols <- c(
    "sample_id", "sample_type", "is_qc", "batch", "plate", "run_order",
    "case_status", "case_control_match", "center", "sex", "age"
  )
  expect_identical(names(metab)[seq_along(meta_cols)], meta_cols)

  feat_cols <- setdiff(names(metab), meta_cols)
  expect_length(feat_cols, 30L)
  expect_true(all(grepl("@", feat_cols, fixed = TRUE)))
  expect_true(all(vapply(metab[feat_cols], is.numeric, logical(1))))

  # QC vs study sample invariants
  expect_identical(sum(metab$is_qc), 36L)
  expect_identical(sum(!metab$is_qc), 180L)
  expect_true(all(metab$sample_type[metab$is_qc] == "sQC"))
  expect_true(all(metab$sample_type[!metab$is_qc] == "Sample"))
  expect_true(all(is.na(metab$case_status[metab$is_qc])))
  expect_true(all(is.na(metab$case_control_match[metab$is_qc])))

  # Matched 1:1 case-control pairs (90 pairs, 1 case and 1 control each)
  study <- metab[!metab$is_qc, ]
  pair_counts <- table(study$case_control_match)
  expect_length(pair_counts, 90L)
  expect_true(all(pair_counts == 2L))
  pair_cases <- tapply(study$case_status, study$case_control_match, sum)
  expect_true(all(pair_cases == 1L))

  # Batch, plate, and run-order structure
  expect_identical(levels(metab$batch), paste0("Batch", 1:3))
  expect_identical(levels(metab$plate), paste0("Plate", 1:6))
  expect_identical(metab$run_order, seq_len(216L))

  # All non-missing intensities are strictly positive
  feat_vals <- unlist(metab[feat_cols], use.names = FALSE)
  expect_true(anyNA(feat_vals))
  expect_true(all(feat_vals[!is.na(feat_vals)] > 0))

  # Bundled dataset matches seed = 42 (allow 1-ULP BLAS tolerance across OSes)
  expect_identical(metab[meta_cols], example_metabolomics[meta_cols])
  expect_equal(metab, example_metabolomics, tolerance = 1e-12)
})

test_that("build_omics_synthetic('proteomics') produces expected structure and matches example_proteomics", {
  prot <- build_omics_synthetic("proteomics", seed = 42)

  expect_s3_class(prot, "data.frame")
  expect_identical(dim(prot), c(210L, 48L))
  expect_identical(rownames(prot), as.character(seq_len(210L)))

  meta_cols <- c(
    "sample_id", "subcohort", "case_status",
    "batch", "plate", "center", "sex", "age"
  )
  expect_identical(names(prot)[seq_along(meta_cols)], meta_cols)

  feat_cols <- setdiff(names(prot), meta_cols)
  expect_length(feat_cols, 40L)
  expect_true(all(vapply(prot[feat_cols], is.numeric, logical(1))))

  # Case-cohort invariants: 140 subcohort (20 cases, 120 non-cases) + 70 extra cases
  expect_identical(sum(prot$subcohort), 140L)
  expect_identical(sum(!prot$subcohort), 70L)
  expect_identical(sum(prot$case_status == 1L), 90L)
  expect_identical(sum(prot$case_status[prot$subcohort] == 1L), 20L)
  expect_identical(sum(prot$case_status[!prot$subcohort] == 1L), 70L)

  expect_identical(levels(prot$batch), paste0("Batch", 1:3))
  expect_identical(levels(prot$plate), paste0("Plate", 1:6))
  expect_identical(levels(prot$center), c("C1", "C2", "C3"))
  expect_identical(levels(prot$sex), c("F", "M"))

  feat_vals <- unlist(prot[feat_cols], use.names = FALSE)
  expect_true(anyNA(feat_vals))
  expect_true(all(feat_vals[!is.na(feat_vals)] > 0))

  expect_identical(prot[meta_cols], example_proteomics[meta_cols])
  expect_equal(prot, example_proteomics, tolerance = 1e-12)
})

test_that("build_omics_synthetic respects seed reproducibility and validates type", {
  m1 <- build_omics_synthetic("metabolomics", seed = 101)
  m2 <- build_omics_synthetic("metabolomics", seed = 101)
  m3 <- build_omics_synthetic("metabolomics", seed = 202)
  expect_identical(m1, m2)
  expect_false(identical(m1, m3))

  p1 <- build_omics_synthetic("proteomics", seed = 101)
  p2 <- build_omics_synthetic("proteomics", seed = 101)
  p3 <- build_omics_synthetic("proteomics", seed = 202)
  expect_identical(p1, p2)
  expect_false(identical(p1, p3))

  expect_error(
    build_omics_synthetic(type = "lipidomics"),
    "should be one of"
  )
})
