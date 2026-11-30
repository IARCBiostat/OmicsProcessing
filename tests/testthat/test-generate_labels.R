test_that("generate_labels returns 'FALSE' for all disabled steps", {
  labels <- generate_labels(
    exclusion_extreme_feature = FALSE,
    missing_pct_feature = 0.2,
    exclusion_extreme_sample = FALSE,
    missing_pct_sample = 0.3,
    imputation = FALSE,
    imputation_method = "LOD",
    transformation = FALSE,
    transformation_method = "log",
    outlier = FALSE,
    plate_correction = FALSE,
    centre_scale = FALSE
  )

  expected_names <- c(
    "LABEL_exclusion_extreme_feature",
    "LABEL_exclusion_extreme_sample",
    "LABEL_imputation",
    "LABEL_transformation",
    "LABEL_outlier",
    "LABEL_plate_correction",
    "LABEL_centre_scale"
  )
  expect_type(labels, "list")
  expect_named(labels, expected_names)
  expect_identical(
    unname(unlist(labels)),
    rep("FALSE", length(expected_names))
  )
})

test_that("generate_labels formats all enabled steps with values and flags", {
  labels <- generate_labels(
    exclusion_extreme_feature = TRUE,
    missing_pct_feature = 0.25,
    exclusion_extreme_sample = TRUE,
    missing_pct_sample = 0.5,
    imputation = TRUE,
    imputation_method = "RF",
    transformation = TRUE,
    transformation_method = "inverse_normal",
    outlier = TRUE,
    plate_correction = TRUE,
    centre_scale = TRUE
  )

  expect_identical(
    labels,
    list(
      LABEL_exclusion_extreme_feature = "0.25",
      LABEL_exclusion_extreme_sample = "0.5",
      LABEL_imputation = "RF",
      LABEL_transformation = "inverse_normal",
      LABEL_outlier = "TRUE",
      LABEL_plate_correction = "TRUE",
      LABEL_centre_scale = "TRUE"
    )
  )
})

test_that("generate_labels coerces numeric thresholds and handles mixed flags", {
  labels <- generate_labels(
    exclusion_extreme_feature = TRUE,
    missing_pct_feature = "0.20",
    exclusion_extreme_sample = FALSE,
    imputation = TRUE,
    imputation_method = "LCMD",
    transformation = FALSE,
    outlier = TRUE,
    plate_correction = FALSE,
    centre_scale = TRUE
  )

  expect_identical(labels$LABEL_exclusion_extreme_feature, "0.2")
  expect_identical(labels$LABEL_exclusion_extreme_sample, "FALSE")
  expect_identical(labels$LABEL_imputation, "LCMD")
  expect_identical(labels$LABEL_transformation, "FALSE")
  expect_identical(labels$LABEL_outlier, "TRUE")
  expect_identical(labels$LABEL_plate_correction, "FALSE")
  expect_identical(labels$LABEL_centre_scale, "TRUE")
})
