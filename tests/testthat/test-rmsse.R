test_that("F_to_rmsse | CIs match Steiger (2004) worked examples", {
  # Example 3: 4 groups, n = 20, F(3, 76) = 5, 95% CI (Table: 0.1764, 0.7367)
  res <- F_to_rmsse(
    5,
    df = 3,
    df_error = 76,
    n = 80,
    cells = 4,
    alternative = "two.sided"
  )
  expect_equal(res$RMSSE, 0.5)
  expect_equal(res$CI_low, 0.1764, tolerance = 1e-3)
  expect_equal(res$CI_high, 0.7367, tolerance = 1e-3)

  # Example 5: 2 x 3 x 7, n = 6, A main effect F(1, 210) = 4.2708, 90% CI
  res <- F_to_rmsse(
    4.2708,
    df = 1,
    df_error = 210,
    n = 252,
    cells = 2,
    ci = 0.9,
    alternative = "two.sided"
  )
  expect_equal(res$CI_low, 0.028256, tolerance = 1e-2)
  expect_equal(res$CI_high, 0.331167, tolerance = 1e-3)

  # Example 6: 2 x 7, n = 4, AB interaction F(6, 42) = 2.5, 90% CI
  res <- F_to_rmsse(
    2.5,
    df = 6,
    df_error = 42,
    n = 56,
    cells = 14,
    ci = 0.9,
    alternative = "two.sided"
  )
  expect_equal(res$CI_low, 0.1389, tolerance = 1e-3)
  expect_equal(res$CI_high, 1.0382, tolerance = 1e-3)
})

test_that("F_to_rmsse | noncentrality limits", {
  # MBESS::conf.limits.ncf(f, conf.level = 0.9, df.1 = , df.2 = ), MBESS 5.0.1
  ncp_low <- c(3.0390021, 0.46280022, 19.380003)
  ncp_high <- c(28.8153564, 25.86888961, 71.549259)

  df <- c(3, 6, 4)
  n <- c(80, 56, 55)
  cells <- c(4, 14, 5)
  res <- F_to_rmsse(
    c(5, 2.5, 11.221),
    df = df,
    df_error = c(76, 42, 50),
    n = n,
    cells = cells,
    ci = 0.9,
    alternative = "two.sided"
  )
  expect_equal(res$CI_low, sqrt(ncp_low / (n / cells * df)), tolerance = 1e-3)
  expect_equal(res$CI_high, sqrt(ncp_high / (n / cells * df)), tolerance = 1e-3)

  expect_warning(F_to_rmsse(5, 3, 76, n = 80), "cells")
})

test_that("rmsse | one-way design", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fit <- aov(mpg ~ cyl, data = d)
  res <- rmsse(fit, alternative = "two.sided")

  # the squared deviations are weighted by the group sizes (11, 7, 14)
  means <- tapply(d$mpg, d$cyl, mean)
  w <- table(d$cyl) / mean(table(d$cyl))
  z <- (means - mean(d$mpg)) / insight::get_sigma(fit)
  expect_equal(res$RMSSE, sqrt(sum(w * z^2) / 2), ignore_attr = TRUE)
  expect_identical(res$Parameter, "cyl")
  expect_lt(res$CI_low, res$RMSSE)
  expect_lt(res$RMSSE, res$CI_high)

  # ci = NULL
  expect_false("CI_low" %in% colnames(rmsse(fit, ci = NULL)))
})

test_that("rmsse | oneway.test", {
  fit <- aov(mpg ~ factor(cyl), data = mtcars)
  onew <- oneway.test(mpg ~ factor(cyl), data = mtcars, var.equal = TRUE)
  res <- rmsse(fit, ci = 0.9, alternative = "two.sided")

  expect_equal(
    rmsse(onew, ci = 0.9, alternative = "two.sided"),
    res[, -1],
    ignore_attr = TRUE
  )
  expect_equal(
    effectsize(onew, type = "rmsse", ci = 0.9, alternative = "two.sided"),
    res[, -1],
    ignore_attr = TRUE
  )

  # Welch's test does not give the sample size
  onew <- oneway.test(mpg ~ factor(cyl), data = mtcars)
  expect_error(rmsse(onew, verbose = FALSE), "F_to_rmsse")
  expect_error(rmsse(t.test(mtcars$mpg)), "one-way")
})

test_that("rmsse | factorial design", {
  npk2 <- within(npk, {
    N <- factor(N)
    P <- factor(P)
  })
  fit <- aov(yield ~ N * P, npk2)
  expect_warning(rmsse(fit), "Type I")
  res <- rmsse(fit, ci = 0.9, alternative = "two.sided", verbose = FALSE)
  tab <- anova(fit)
  expect_identical(res$Parameter, c("N", "P", "N:P"))
  # cells = product of levels
  expect_equal(
    res$RMSSE,
    sqrt(tab[["F value"]][1:3] / (24 / c(2, 2, 4))),
    ignore_attr = TRUE
  )
  expect_equal(
    res[3, c("CI_low", "CI_high")],
    F_to_rmsse(
      tab[["F value"]][3],
      1,
      20,
      n = 24,
      cells = 4,
      ci = 0.9,
      alternative = "two.sided"
    )[c("CI_low", "CI_high")],
    ignore_attr = TRUE
  )

  # a glm with a Gaussian family is the same model
  expect_equal(
    rmsse(glm(yield ~ N * P, data = npk2), verbose = FALSE)$RMSSE,
    res$RMSSE,
    ignore_attr = TRUE
  )
})

test_that("rmsse | type", {
  skip_if_not_installed("car")

  d <- transform(mtcars, cyl = factor(cyl), am = factor(am))
  contrasts(d$cyl) <- contr.sum
  contrasts(d$am) <- contr.sum
  fit <- lm(mpg ~ cyl * am, data = d)
  n_per_level <- 32 / c(3, 2, 6)

  for (type in 1:3) {
    res <- rmsse(fit, type = type, verbose = FALSE)
    f <- if (type == 1) {
      anova(fit)[c("cyl", "am", "cyl:am"), "F value"]
    } else {
      car::Anova(fit, type = type)[c("cyl", "am", "cyl:am"), "F value"]
    }
    expect_equal(res$RMSSE, sqrt(f / n_per_level), ignore_attr = TRUE)
    expect_identical(attr(res, "anova_type"), type + 0)
  }

  expect_no_warning(rmsse(fit, type = 2))
  expect_identical(rmsse(fit, type = "III"), rmsse(fit, type = 3))
  expect_output(print(rmsse(fit, type = 2)), "(Type II)", fixed = TRUE)
  expect_error(rmsse(fit, type = 4), "type")
})

test_that("rmsse | counts observed cells", {
  # balanced nested design, 5 observations per cell: psi = sqrt(F / 5)
  d <- expand.grid(B = 1:3, A = 1:4, r = 1:5)
  d$A <- factor(d$A)
  d$B1 <- factor(d$B)
  d$B2 <- interaction(d$A, d$B1, drop = TRUE)
  set.seed(1)
  d$y <- rnorm(60) + d$B

  # labels of B reused within A, and unique labels
  for (fit in list(lm(y ~ A / B1, d), lm(y ~ A / B2, d))) {
    res <- rmsse(fit, verbose = FALSE)
    f <- anova(fit)[["F value"]][1:2]
    expect_equal(res$RMSSE, sqrt(f / c(15, 5)), ignore_attr = TRUE)
  }

  # crossed design with one empty cell: 11 cells of 5 observations
  e <- d[!(d$A == "1" & d$B == 1), ]
  fit <- lm(y ~ A * B1, e)
  res <- rmsse(fit, verbose = FALSE)
  f <- anova(fit)[["F value"]][1:3]
  n_per_level <- c(55 / 4, 55 / 3, 5)
  expect_equal(res$RMSSE, sqrt(f / n_per_level), ignore_attr = TRUE)

  # a cell in which all weights are zero is empty, too
  fit <- lm(y ~ A * B1, d, weights = as.numeric(!(d$A == "1" & d$B == 1)))
  expect_equal(
    rmsse(fit, verbose = FALSE)$RMSSE,
    res$RMSSE,
    tolerance = 1e-8
  )
})

test_that("rmsse | unsupported models and terms", {
  d <- transform(mtcars, cyl = factor(cyl))

  fit <- lm(mpg ~ cyl + wt, d)
  expect_warning(expect_warning(rmsse(fit), "factors"), "Type I")
  res <- rmsse(fit, verbose = FALSE)
  expect_true(is.na(res$RMSSE[2]))

  expect_error(rmsse(glm(am ~ cyl, binomial(), d)), "linear")
  expect_error(rmsse(glm(mpg ~ cyl, gaussian("log"), d)), "linear")
  expect_error(rmsse(lm(cbind(mpg, hp) ~ cyl, d)), "linear")
  expect_error(rmsse(aov(yield ~ N + Error(block), npk)), "aovlist")
  expect_error(rmsse(anova(fit)), "fitted model")
  expect_error(rmsse(lm(mpg ~ cyl - 1, d)), "intercept")
  expect_error(rmsse(lm(mpg ~ 1, d)), "no predictors")
})
