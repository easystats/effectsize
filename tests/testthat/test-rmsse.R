test_that("rmsse CIs match Steiger (2004) worked examples", {
  # Example 3: 4 groups, n = 20, F(3, 76) = 5, 95% CI (Table: 0.1764, 0.7367)
  res <- F_to_rmsse(
    5,
    df = 3,
    df_error = 76,
    n = 80,
    cells = 4,
    alternative = "two.sided"
  )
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

test_that("F_to_rmsse agrees with MBESS::conf.limits.ncf", {
  skip_if_not_installed("MBESS")
  cases <- list(
    c(5, 3, 76, 80, 4),
    c(2.5, 6, 42, 56, 14),
    c(11.221, 4, 50, 55, 5)
  )
  for (p in cases) {
    ncp <- unlist(MBESS::conf.limits.ncf(
      p[1],
      conf.level = 0.9,
      df.1 = p[2],
      df.2 = p[3]
    )[c("Lower.Limit", "Upper.Limit")])
    res <- F_to_rmsse(
      p[1],
      p[2],
      p[3],
      n = p[4],
      cells = p[5],
      ci = 0.9,
      alternative = "two.sided"
    )
    scale <- p[4] / p[5] * p[2]
    expect_equal(
      c(res$CI_low, res$CI_high),
      unname(sqrt(ncp / scale)),
      tolerance = 1e-3
    )
  }
})

test_that("rmsse() for models", {
  # one-way: RMSSE = sqrt(SS_between / ((k - 1) * n_psi * MSE))
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fit <- aov(mpg ~ cyl, data = d)
  res <- rmsse(fit, alternative = "two.sided")

  means <- tapply(d$mpg, d$cyl, mean)
  n_j <- table(d$cyl)
  mse <- sum(residuals(fit)^2) / fit$df.residual
  ss_b <- sum(n_j * (means - mean(d$mpg))^2)
  n_psi <- nrow(d) / 3
  expect_equal(res$RMSSE, sqrt(ss_b / (2 * n_psi * mse)), ignore_attr = TRUE)
  expect_identical(res$Parameter, "cyl")
  expect_lt(res$CI_low, res$RMSSE)
  expect_lt(res$RMSSE, res$CI_high)

  # formula interface
  expect_equal(
    rmsse(mpg ~ cyl, data = d, alternative = "two.sided"),
    res,
    ignore_attr = TRUE
  )
  expect_error(rmsse(mpg ~ cyl), "data")

  # factorial: cells = product of levels
  npk2 <- within(npk, {
    N <- factor(N)
    P <- factor(P)
  })
  fit <- aov(yield ~ N * P, npk2)
  res <- rmsse(fit, ci = 0.9, alternative = "two.sided")
  tab <- anova(fit)
  expect_identical(res$Parameter, c("N", "P", "N:P"))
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

  # numeric predictors
  expect_warning(
    rmsse(lm(mpg ~ factor(cyl) + wt, mtcars)),
    "factors"
  )
  res <- suppressWarnings(rmsse(lm(mpg ~ factor(cyl) + wt, mtcars)))
  expect_true(is.na(res$RMSSE[2]))

  # ci = NULL
  res <- rmsse(fit, ci = NULL)
  expect_false("CI_low" %in% colnames(res))
  expect_error(rmsse(glm(am ~ factor(cyl), binomial(), mtcars)), "linear")
})

test_that("rmsse() counts observed cells", {
  # balanced nested design, 5 observations per cell: psi = sqrt(F / 5)
  d <- expand.grid(B = 1:3, A = 1:4, r = 1:5)
  d$A <- factor(d$A)
  d$B1 <- factor(d$B)
  d$B2 <- interaction(d$A, d$B1, drop = TRUE)
  set.seed(1)
  d$y <- rnorm(60) + d$B

  # labels of B reused within A, and unique labels
  for (fit in list(lm(y ~ A / B1, d), lm(y ~ A / B2, d))) {
    res <- rmsse(fit)
    f <- anova(fit)[["F value"]][1:2]
    expect_equal(res$RMSSE, sqrt(f / c(15, 5)), ignore_attr = TRUE)
  }

  # crossed design with one empty cell: 11 cells of 5 observations
  e <- d[!(d$A == "1" & d$B == 1), ]
  fit <- lm(y ~ A * B1, e)
  res <- rmsse(fit)
  f <- anova(fit)[["F value"]][1:3]
  n_per_level <- c(55 / 4, 55 / 3, 5)
  expect_equal(res$RMSSE, sqrt(f / n_per_level), ignore_attr = TRUE)

  # a cell in which all weights are zero is empty, too
  fit <- lm(y ~ A * B1, d, weights = as.numeric(!(d$A == "1" & d$B == 1)))
  expect_equal(rmsse(fit)$RMSSE, res$RMSSE, tolerance = 1e-8)
})
