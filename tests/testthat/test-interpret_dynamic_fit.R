# cutoffs of the Hu and Bentler model from McNeish and Wolf (2024, Supplemental
# Chapter D) for CFI and RMSEA, made-up values for the others
.dynamic_fit_example <- function(labels = TRUE) {
  x <- data.frame(
    Index = rep(c("CFI", "RMSEA", "RMSEA_CI_high", "SRMR"), each = 4),
    MAD = rep(c(0, 0.038, 0.05, 0.06), 4),
    MAD_simulated = rep(c(0, 0.037, 0.048, 0.058), 4),
    Cutoff = c(
      0.994, 0.963, 0.938, 0.905,
      0.023, 0.06, 0.08, 0.099,
      0.035, 0.069, 0.089, 0.108,
      0.03, 0.045, 0.055, 0.065
    ),
    Sensitivity = rep(c(NA, 0.95, 0.95, 0.95), 4),
    Specificity = 0.95,
    stringsAsFactors = FALSE
  )
  attr(x, "fit_indices") <- c(CFI = 0.95, RMSEA = 0.07, RMSEA_CI_high = 0.12, SRMR = 0.04)
  if (labels) {
    attr(x, "labels") <- c(`0.038` = "close", `0.05` = "fair", `0.06` = "mediocre")
  }
  class(x) <- c("performance_dynamic_fit", "data.frame")
  x
}

test_that("interpret_cfi(), interpret_rmsea() and interpret_srmr() use dynamic cutoffs", {
  dfi <- .dynamic_fit_example()
  expect_identical(
    as.character(interpret_cfi(c(0.97, 0.963, 0.95, 0.92, 0.9), rules = dfi)),
    c("close", "close", "fair", "mediocre", "poor")
  )
  expect_identical(
    as.character(interpret_rmsea(c(0.05, 0.06, 0.07, 0.09, 0.11), rules = dfi)),
    c("close", "close", "fair", "mediocre", "poor")
  )
  expect_identical(
    as.character(interpret_srmr(c(0.04, 0.05, 0.07), rules = dfi)),
    c("close", "fair", "poor")
  )
  expect_identical(attr(attr(interpret_cfi(0.95, rules = dfi), "rules"), "rule_name"), "dynamic")
})

test_that("interpret() returns the interpretation of the model's fit indices", {
  out <- interpret(.dynamic_fit_example())
  expect_identical(out$Name, c("CFI", "RMSEA", "RMSEA_CI_high", "SRMR"))
  expect_equal(out$Value, c(0.95, 0.07, 0.12, 0.04), ignore_attr = TRUE)
  expect_identical(as.character(out$Interpretation), c("fair", "fair", "poor", "close"))
})

test_that("dynamic cutoffs without default MAD values and with unordered cutoffs", {
  dfi <- .dynamic_fit_example(labels = FALSE)
  expect_identical(
    as.character(interpret_rmsea(c(0.05, 0.07, 0.11), rules = dfi)),
    c("MAD < 0.038", "MAD < 0.05", "MAD >= 0.06")
  )
  # simulation error can make the cutoff of a larger MAD stricter
  dfi$Cutoff[dfi$Index == "RMSEA" & dfi$MAD == 0.05] <- 0.055
  expect_identical(as.character(interpret_rmsea(0.059, rules = dfi)), "MAD < 0.038")
  dfi <- dfi[dfi$Index != "SRMR", ]
  expect_error(interpret_srmr(0.05, rules = dfi), "contain no SRMR")
})

test_that("interpret() works with performance::dynamic_fit_cutoffs()", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")
  skip_if_not(exists("dynamic_fit_cutoffs", asNamespace("performance")))
  model <- lavaan::cfa(
    "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6",
    data = lavaan::HolzingerSwineford1939
  )
  set.seed(1)
  dfi <- performance::dynamic_fit_cutoffs(model, iterations = 10, verbose = FALSE)
  out <- interpret(dfi)
  expect_identical(out$Name, c("CFI", "RMSEA", "RMSEA_CI_high", "SRMR"))
  expect_true(all(out$Interpretation %in% c("close", "fair", "mediocre", "poor")))
})
