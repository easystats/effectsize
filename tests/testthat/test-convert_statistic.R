test_that("xtab", {
  xtab <- as.table(rbind(
    c(762, 327, 468),
    c(484, 239, 477),
    c(484, 239, 477)
  ))
  chisq <- chisq.test(xtab, correct = FALSE)

  res <- chisq_to_cramers_v(
    chisq$statistic,
    n = sum(xtab),
    nrow = nrow(xtab),
    ncol = ncol(xtab)
  )
  expect_equal(res, cramers_v(xtab), ignore_attr = TRUE)

  res <- chisq_to_cohens_w(
    chisq$statistic,
    n = sum(xtab),
    nrow = nrow(xtab),
    ncol = ncol(xtab)
  )
  expect_equal(res, cohens_w(xtab), ignore_attr = TRUE)
})

test_that("r", {
  res1 <- cor.test(iris[[1]], iris[[2]])

  res2 <- t_to_r(t = res1$statistic, res1$parameter)
  expect_equal(res2$r, res1$estimate, tolerance = 0.01, ignore_attr = TRUE)
  expect_equal(
    res2$CI_low,
    res1$conf.int[1],
    tolerance = 0.02,
    ignore_attr = TRUE
  )
  expect_equal(
    res2$CI_high,
    res1$conf.int[2],
    tolerance = 0.01,
    ignore_attr = TRUE
  )

  res3 <- F_to_r(res1$statistic^2, 1, res1$parameter)
  expect_equal(res3$r, -res1$estimate, tolerance = 0.01, ignore_attr = TRUE)
  expect_equal(
    res3$CI_low,
    -res1$conf.int[2],
    tolerance = 0.02,
    ignore_attr = TRUE
  )
  expect_equal(
    res3$CI_high,
    -res1$conf.int[1],
    tolerance = 0.02,
    ignore_attr = TRUE
  )
  expect_error(F_to_r(3, 2, 3), "df")

  res4 <- z_to_r(res1$statistic, res1$parameter)
  expect_equal(res4$r, res1$estimate, tolerance = 0.01, ignore_attr = TRUE)
  expect_equal(
    res4$CI_low,
    res1$conf.int[1],
    tolerance = 0.02,
    ignore_attr = TRUE
  )
  expect_equal(
    res4$CI_high,
    res1$conf.int[2],
    tolerance = 0.02,
    ignore_attr = TRUE
  )
})

test_that("d", {
  res <- t_to_d(4, 68)
  expect_equal(res$d, 0.970, tolerance = 0.01)
  expect_equal(res$CI_low, 0.464, tolerance = 0.01)
  expect_equal(res$CI_high, 1.469, tolerance = 0.01)

  res <- t_to_d(4, 68, paired = TRUE)
  expect_equal(res$d, 0.970 / 2, tolerance = 0.01)
  expect_equal(res$CI_low, 0.464 / 2, tolerance = 0.01)
  expect_equal(res$CI_high, 1.469 / 2, tolerance = 0.01)

  res <- F_to_d(16, 1, 68)
  expect_equal(res$d, 0.970, tolerance = 0.01)
  expect_equal(res$CI_low, 0.464, tolerance = 0.01)
  expect_equal(res$CI_high, 1.469, tolerance = 0.01)
  expect_error(F_to_d(16, 2, 68), "df")

  res <- z_to_d(4, 68)
  expect_equal(res$d, 0.970, tolerance = 0.01)
  expect_equal(res$CI_low, 0.494, tolerance = 0.01)
  expect_equal(res$CI_high, 1.446, tolerance = 0.01)
})

test_that("eta2", {
  res <- F_to_eta2(4, 3, 123)
  expect_equal(res[[1]], 0.089, tolerance = 0.01)
  expect_equal(res$CI_low, 0.014, tolerance = 0.02)
  expect_equal(res$CI_high, 1)
  expect_equal(t_to_eta2(2, 123), F_to_eta2(4, 1, 123))

  res <- F_to_epsilon2(4, 3, 123)
  expect_equal(res[[1]], 0.067, tolerance = 0.01)
  expect_equal(res$CI_low, 0.002, tolerance = 0.01)
  expect_equal(res$CI_high, 1)
  expect_equal(t_to_epsilon2(2, 123), F_to_epsilon2(4, 1, 123))

  res <- F_to_omega2(4, 3, 123)
  expect_equal(res[[1]], 0.066, tolerance = 0.01)
  expect_equal(res$CI_low, 0.002, tolerance = 0.01)
  expect_equal(res$CI_high, 1)
  expect_equal(t_to_epsilon2(2, 123), F_to_epsilon2(4, 1, 123))

  res <- F_to_eta2(4, 3, 123)
  resf2 <- F_to_f2(4, 3, 123)
  resf <- F_to_f(4, 3, 123)
  expect_equal(resf2[[1]], res[[1]] / (1 - res[[1]]), ignore_attr = TRUE)
  expect_equal(resf[[1]]^2, res[[1]] / (1 - res[[1]]), ignore_attr = TRUE)
  expect_equal(F_to_f(4, 3, 123), F_to_f2(4, 3, 123, squared = FALSE))
  expect_equal(F_to_f2(4, 3, 123), F_to_f(4, 3, 123, squared = TRUE))

  res <- F_to_eta2(3.23, 1, 137)
  expect_equal(res[[1]], 3.23 / (3.23 + 137))
  expect_equal(res$CI_low, 0)
  expect_equal(res$CI_high, 1)
})

test_that("t_to_d() with group sizes (#212)", {
  # unequal groups: matches cohens_d() on raw data
  x <- c(1:10, 3, 5)
  y <- c(7:20)
  tt <- t.test(x, y, var.equal = TRUE)
  d_raw <- cohens_d(x, y, pooled_sd = TRUE)
  d_t <- t_to_d(tt$statistic, tt$parameter, n1 = length(x), n2 = length(y))
  expect_equal(d_t$d, d_raw$Cohens_d, tolerance = 1e-8)
  expect_equal(d_t$CI_low, d_raw$CI_low, tolerance = 1e-4)
  expect_equal(d_t$CI_high, d_raw$CI_high, tolerance = 1e-4)

  # three groups, pairwise contrast (lm), cf. emmeans::eff_size()
  fit <- lm(breaks ~ tension, data = warpbreaks)
  tab <- summary(fit)$coefficients
  n <- table(warpbreaks$tension)
  # coefficient for M vs. L: SE uses the residual SD of the 3 group model
  d <- t_to_d(tab[2, 3], fit$df.residual, n1 = n[["L"]], n2 = n[["M"]])
  expect_equal(d$d, tab[2, 1] / sigma(fit), tolerance = 1e-8)
  expect_equal(abs(d$d), 0.842, tolerance = 1e-3)
  expect_equal(
    abs(t_to_d(tab[3, 3], fit$df.residual, n1 = n[["L"]], n2 = n[["H"]])$d),
    1.239,
    tolerance = 1e-3
  )

  # default is unchanged
  expect_equal(
    t_to_d(2, 20),
    t_to_d(2, 20, n1 = NULL, n2 = NULL)
  )

  # errors
  expect_error(t_to_d(2, 20, n1 = 10), "Both")
  expect_error(t_to_d(2, 20, paired = TRUE, n1 = 10, n2 = 10), "paired")
  expect_error(t_to_d(2, 20, n1 = 0, n2 = 10), "positive")
})
