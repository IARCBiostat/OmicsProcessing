make_mixed_model_fixture <- function(n = 60) {
  set.seed(42)
  batch <- factor(rep(paste0("B", 1:4), each = n / 4))
  age <- rnorm(n, mean = 55, sd = 10)
  sex <- factor(sample(c("F", "M"), n, replace = TRUE))
  b_eff <- c(-1.0, -0.3, 0.4, 1.1)[as.integer(batch)]

  df_feat <- data.frame(
    ID_sample = paste0("S", seq_len(n)),
    f1 = 10 + 0.05 * age + b_eff + rnorm(n, 0, 0.5),
    f2 = 20 - 0.04 * age + 0.8 * b_eff + rnorm(n, 0, 0.5),
    stringsAsFactors = FALSE
  )
  df_meta_s <- data.frame(
    ID_sample = df_feat$ID_sample,
    batch = batch,
    age = age,
    sex = sex,
    stringsAsFactors = FALSE
  )
  df_meta_f <- data.frame(
    Name = c("f1", "f2"),
    stringsAsFactors = FALSE
  )
  list(
    data_features = df_feat,
    data_samples = df_meta_s,
    data_meta_features = df_meta_f
  )
}

test_that("normalization_residualMixedModels succeeds with a single fixed effect (lme4)", {
  inp <- make_mixed_model_fixture()

  out <- normalization_residualMixedModels(
    list = inp,
    identifier = "ID_sample",
    listRandom = "batch",
    listFixedToKeep = "age",
    listFixedToRemove = NULL,
    HeteroSked = NULL
  )

  expect_equal(nrow(out), nrow(inp$data_features))
  expect_equal(names(out), names(inp$data_features))
  expect_false(anyNA(out$f1))
  expect_false(anyNA(out$f2))
})

test_that("normalization_residualMixedModels succeeds with a single fixed effect (nlme HeteroSked)", {
  inp <- make_mixed_model_fixture()

  out <- normalization_residualMixedModels(
    list = inp,
    identifier = "ID_sample",
    listRandom = "batch",
    listFixedToKeep = "age",
    listFixedToRemove = NULL,
    HeteroSked = "batch"
  )

  expect_equal(nrow(out), nrow(inp$data_features))
  expect_false(anyNA(out$f1))
  expect_false(anyNA(out$f2))
})

test_that("normalization_residualMixedModels prints VIF when >= 2 fixed effects are supplied", {
  inp <- make_mixed_model_fixture()

  printed <- capture.output(
    out <- normalization_residualMixedModels(
      list = inp,
      identifier = "ID_sample",
      listRandom = "batch",
      listFixedToKeep = "age",
      listFixedToRemove = "sex",
      HeteroSked = NULL
    )
  )

  expect_true(any(grepl("Collinearity \\(VIF\\)", printed)))
  expect_equal(nrow(out), nrow(inp$data_features))
})

test_that("FUNnormalization_residualMixedModels handles NA in Y when listFixedToKeep is NULL", {
  set.seed(1)
  df_mm <- data.frame(
    Y = c(NA_real_, rnorm(59, mean = 10)),
    batch = factor(rep(paste0("B", 1:4), each = 15)),
    x1 = rnorm(60)
  )

  out_lme4 <- FUNnormalization_residualMixedModels(
    df = df_mm,
    listRandom = "batch",
    listFixedToKeep = NULL,
    listFixedToRemove = "x1",
    HeteroSked = NULL,
    i = "f1"
  )
  expect_true(is.na(out_lme4[1]))
  expect_false(anyNA(out_lme4[-1]))

  out_nlme <- FUNnormalization_residualMixedModels(
    df = df_mm,
    listRandom = "batch",
    listFixedToKeep = NULL,
    listFixedToRemove = "x1",
    HeteroSked = "batch",
    i = "f1"
  )
  expect_true(is.na(out_nlme[1]))
  expect_false(anyNA(out_nlme[-1]))
})

test_that("normalization_residualMixedModels validates listRandom, HeteroSked, and row counts", {
  inp <- make_mixed_model_fixture()

  expect_error(
    normalization_residualMixedModels(inp, identifier = "ID_sample", listRandom = NULL, listFixedToKeep = "age"),
    "listRandom"
  )

  inp_h <- inp
  inp_h$data_samples$plate <- factor(rep(1:2, each = nrow(inp$data_samples) / 2))
  expect_error(
    normalization_residualMixedModels(inp_h, identifier = "ID_sample", listRandom = "batch", listFixedToKeep = "age", HeteroSked = "plate"),
    "HeteroSked"
  )

  inp_mismatch <- inp
  inp_mismatch$data_samples <- inp$data_samples[1:10, , drop = FALSE]
  expect_error(
    normalization_residualMixedModels(inp_mismatch, identifier = "ID_sample", listRandom = "batch", listFixedToKeep = "age"),
    "col_samples should be the same"
  )
})

test_that("normalization_residualMixedModels handles subset data_meta_features and preserves row order", {
  inp <- make_mixed_model_fixture()
  # Reorder input rows so they are not alphabetically sorted
  perm <- c(10, 2, 1, setdiff(seq_len(nrow(inp$data_features)), c(10, 2, 1)))
  inp$data_features <- inp$data_features[perm, , drop = FALSE]
  inp$data_samples <- inp$data_samples[perm, , drop = FALSE]
  inp$data_meta_features <- data.frame(Name = "f1", stringsAsFactors = FALSE)

  out <- normalization_residualMixedModels(
    list = inp,
    identifier = "ID_sample",
    listRandom = "batch",
    listFixedToKeep = "age"
  )

  expect_identical(names(out), c("ID_sample", "f1"))
  expect_identical(out$ID_sample, inp$data_features$ID_sample)
  expect_false(anyNA(out$f1))
})
