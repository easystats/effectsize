test_that("cohens_d() / hedges_g() / glass_delta() store standard errors (#425)", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  skip_if_not_installed("parameters")

  x <- mtcars$mpg[mtcars$am == 0]
  y <- mtcars$mpg[mtcars$am == 1]

  # not available
  expect_warning(standard_error(cohens_d(x, y, pooled_sd = FALSE)))

  args <- list(
    m1i = mean(x),
    sd1i = sd(x),
    n1i = length(x),
    m2i = mean(y),
    sd2i = sd(y),
    n2i = length(y)
  )

  # Reference: metafor::escalc(), measure "SMD" (Hedges & Olkin, 1985)
  ref_d <- do.call(
    metafor::escalc,
    c(list(measure = "SMD", correct = FALSE), args)
  )
  ref_g <- do.call(metafor::escalc, c(list(measure = "SMD"), args))

  d <- cohens_d(x, y)
  g <- hedges_g(x, y)
  expect_equal(d[[1]], as.numeric(ref_d$yi), tolerance = 1e-8)
  expect_equal(
    parameters::standard_error(d)$SE,
    sqrt(as.numeric(ref_d$vi)),
    tolerance = 1e-8
  )
  expect_equal(g[[1]], as.numeric(ref_g$yi), tolerance = 1e-8)
  # Borenstein et al. (2009, eq. 4.24): Var(g) = J^2 * Var(d), with
  # J = g / d. (metafor evaluates the variance at g instead.)
  J <- g[[1]] / d[[1]]
  expect_equal(
    parameters::standard_error(g)$SE,
    J * sqrt(as.numeric(ref_d$vi)),
    tolerance = 1e-8
  )
  expect_identical(parameters::standard_error(d)$Parameter, "Cohens_d")

  # one sample: 1 / n + d^2 / (2 n) (Borenstein et al., 2009, eq. 4.28)
  d1 <- cohens_d(mtcars$wt)
  n <- nrow(mtcars)
  expect_equal(
    attr(d1, "SE"),
    sqrt(1 / n + d1[[1]]^2 / (2 * n)),
    tolerance = 1e-8
  )

  skip()
  ref_delta <- do.call(
    metafor::escalc,
    c(list(measure = "SMD1", correct = TRUE), args)
  )
  delta <- glass_delta(x, y)
  expect_equal(delta[[1]], as.numeric(ref_delta$yi), tolerance = 1e-8)
  expect_equal(
    standard_error(delta)$SE,
    sqrt(as.numeric(ref_delta$vi)),
    tolerance = 1e-8
  )
})

test_that("cohens_g()", {
  data("screening_test")
  tests <- table(Test1 = screening_test$Test1, Test2 = screening_test$Test2)
  a <- tests[1, 2]
  b <- tests[2, 1]
  p <- max(a, b) / (a + b)
  g <- cohens_g(tests)
  expect_equal(standard_error(g)$SE, sqrt(p * (1 - p) / (a + b)))
})

test_that("means_ratio()", {
  x <- c(1.83, 0.50, 1.62, 2.48, 1.68, 1.88, 1.55, 3.06, 1.30)
  y <- c(0.878, 0.647, 0.598, 2.05, 1.06, 1.29, 1.06, 3.14, 1.29)
  es <- means_ratio(x, y)
  es_se <- expect_no_warning(standard_error(es))
  expect_identical(nrow(es_se), nrow(es))
})

test_that("r2_semipartial()", {
  es <- r2_semipartial(lm(mpg ~ am + cyl, data = mtcars))
  es_se <- expect_no_warning(standard_error(es))
  expect_identical(nrow(es_se), nrow(es))
})

test_that("repeated_measures_d()", {
  data("preferences2025")
  es <- repeated_measures_d(Pair(chocolate, poop) ~ 1, data = preferences2025)
  es_se <- expect_no_warning(standard_error(es))
  expect_identical(nrow(es_se), nrow(es))
})

test_that("xtab diff", {
  data("RCT_table")

  es <- cohens_h(RCT_table)
  es_se <- expect_no_warning(standard_error(es))
  expect_identical(nrow(es_se), nrow(es))

  es <- arr(RCT_table)
  es_se <- expect_no_warning(standard_error(es))
  expect_identical(nrow(es_se), nrow(es))

  es <- arr(RCT_table, ci = 0.95)
  es_se <- expect_no_warning(standard_error(es))
  expect_identical(nrow(es_se), nrow(es))

  es <- oddsratio(RCT_table)
  expect_warning(standard_error(es), "log scale")
  es_se <- expect_no_warning(standard_error(es, verbose = FALSE))
  expect_identical(nrow(es_se), nrow(es))

  es <- riskratio(RCT_table)
  expect_warning(standard_error(es), "log scale")
  es_se <- expect_no_warning(standard_error(es, verbose = FALSE))
  expect_identical(nrow(es_se), nrow(es))
})

test_that("extract CIs", {
  d <- cohens_d(mpg ~ am, data = mtcars, ci = 0.95)
  d_ci <- ci(d)
  expect_s3_class(d_ci, "data.frame")
  expect_identical(d_ci$Parameter, "Cohens_d")
  expect_identical(nrow(d_ci), nrow(d))

  e <- eta_squared(
    aov(mpg ~ am * cyl, data = mtcars),
    ci = 0.95,
    verbose = FALSE
  )
  e_ci <- ci(e)
  expect_s3_class(e_ci, "data.frame")
  expect_identical(e_ci$Parameter, e$Parameter)
})
