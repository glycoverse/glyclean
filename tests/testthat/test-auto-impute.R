test_that("auto_impute uses deterministic defaults with QC samples", {
  exp <- simple_glycoproteomic_exp(10, 50)
  SummarizedExperiment::assay(exp)[1, 1] <- NA
  SummarizedExperiment::colData(exp)$group <- c(
    rep("A", 24),
    rep("B", 24),
    rep("QC", 2)
  )

  called <- NULL
  testthat::local_mocked_bindings(
    impute_min_prob = function(x, ...) {
      called <<- "impute_min_prob"
      SummarizedExperiment::assay(x)[is.na(SummarizedExperiment::assay(x))] <- 0
      x
    },
    .package = "glyclean"
  )

  expect_snapshot(
    imputed <- auto_impute(
      exp,
      group_col = "group"
    )
  )
  expect_equal(called, "impute_min_prob")
  expect_false(any(is.na(SummarizedExperiment::assay(imputed))))
})

test_that("auto_impute chooses defaults by sample count and experiment type", {
  called <- character()
  mark_method <- function(name) {
    function(x, ...) {
      called <<- c(called, name)
      SummarizedExperiment::assay(x)[is.na(SummarizedExperiment::assay(x))] <- 0
      x
    }
  }

  testthat::local_mocked_bindings(
    impute_min_prob = mark_method("impute_min_prob"),
    impute_bpca = mark_method("impute_bpca"),
    impute_miss_forest = mark_method("impute_miss_forest"),
    .package = "glyclean"
  )

  cases <- tibble::tribble(
    ~exp_type         , ~n_samples , ~expected            ,
    "glycomics"       ,         20 , "impute_min_prob"    ,
    "glycoproteomics" ,         20 , "impute_min_prob"    ,
    "glycomics"       ,         50 , "impute_bpca"        ,
    "glycoproteomics" ,         50 , "impute_min_prob"    ,
    "glycomics"       ,        120 , "impute_miss_forest" ,
    "glycoproteomics" ,        120 , "impute_bpca"
  )

  purrr::pwalk(cases, function(exp_type, n_samples, expected) {
    exp <- if (exp_type == "glycomics") {
      simple_exp(10, n_samples)
    } else {
      simple_glycoproteomic_exp(10, n_samples)
    }
    SummarizedExperiment::assay(exp)[1, 1] <- NA

    suppressMessages(auto <- auto_impute(exp, group_col = NULL))
    expect_false(any(is.na(SummarizedExperiment::assay(auto))))
  })

  expect_equal(called, cases$expected)
})

test_that("auto_impute uses min_prob for plain SE inputs", {
  exp <- plain_se(simple_exp(10, 10))
  SummarizedExperiment::assay(exp)[1, 1] <- NA
  withr::local_options(lifecycle_verbosity = "warning")

  called <- NULL
  testthat::local_mocked_bindings(
    impute_min_prob = function(x, ...) {
      called <<- "impute_min_prob"
      SummarizedExperiment::assay(x)[is.na(SummarizedExperiment::assay(x))] <- 0
      x
    },
    .package = "glyclean"
  )

  expect_warning(
    expect_message(
      result <- auto_impute(exp, group_col = NULL),
      'Reason: default for "others" with n_samples = 10\\.'
    ),
    NA
  )
  expect_equal(called, "impute_min_prob")
  expect_s4_class(result, "SummarizedExperiment")
  expect_false(any(is.na(SummarizedExperiment::assay(result))))
})

test_that("plain SE imputation ignores experiment labels at all sample counts", {
  for (n in c(10, 50, 101)) {
    x <- plain_se(simple_exp(4, n))
    S4Vectors::metadata(x)$exp_type <- "glycomics"
    expect_identical(.get_exp_type(x), "others")
    expect_identical(
      suppressMessages(auto_impute(x)),
      impute_min_prob(x, seed = 123)
    )
  }
})

test_that("auto_impute handles missing group_col gracefully", {
  exp <- simple_glycoproteomic_exp(10, 10)
  SummarizedExperiment::assay(exp)[1, 1] <- NA

  testthat::local_mocked_bindings(
    impute_min_prob = function(x, ...) {
      SummarizedExperiment::assay(x)[is.na(SummarizedExperiment::assay(x))] <- 0
      x
    },
    .package = "glyclean"
  )

  # When group_col is NULL, should use default strategy
  expect_snapshot(result <- auto_impute(exp, group_col = NULL))
  expect_glyco_se(result)
  expect_false(any(is.na(SummarizedExperiment::assay(result))))
})

test_that("auto_impute handles non-existent group_col gracefully", {
  exp <- simple_glycoproteomic_exp(10, 10)
  SummarizedExperiment::assay(exp)[1, 1] <- NA

  testthat::local_mocked_bindings(
    impute_min_prob = function(x, ...) {
      SummarizedExperiment::assay(x)[is.na(SummarizedExperiment::assay(x))] <- 0
      x
    },
    .package = "glyclean"
  )

  # When group_col doesn't exist, should use default strategy
  expect_snapshot(result <- auto_impute(exp, group_col = "nonexistent"))
  expect_glyco_se(result)
  expect_false(any(is.na(SummarizedExperiment::assay(result))))
})

test_that("auto_impute validates input", {
  exp <- simple_glycoproteomic_exp(10, 10)
  SummarizedExperiment::assay(exp)[1, 1] <- NA

  testthat::local_mocked_bindings(
    impute_min_prob = function(x, ...) {
      SummarizedExperiment::assay(x)[is.na(SummarizedExperiment::assay(x))] <- 0
      x
    },
    .package = "glyclean"
  )

  # Test invalid exp
  expect_error(auto_impute("not_an_experiment"), "SummarizedExperiment")

  expect_snapshot(result <- auto_impute(exp))
  expect_glyco_se(result)
  expect_false(any(is.na(SummarizedExperiment::assay(result))))
})
