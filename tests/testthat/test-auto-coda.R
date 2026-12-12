test_that("auto_coda rejects unsupported inputs", {
  expect_error(auto_coda(matrix(1:6, nrow = 2)), "SummarizedExperiment")
})

test_that("auto_coda switches methods above 50 features", {
  inputs <- list(simple_exp(50, 4), simple_exp(51, 4))
  called <- character()
  local_mocked_bindings(
    transform_clr = \(x, ...) {
      called <<- c(called, "clr")
      x
    },
    transform_alr = \(x, ...) {
      called <<- c(called, "alr")
      x
    }
  )
  for (input in inputs) {
    expect_warning(result <- suppressMessages(auto_coda(input)), NA)
    expect_identical(result, input)
  }
  expect_identical(called, c("clr", "alr"))
})
