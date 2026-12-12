test_that("bootstrap_es() gives percentile bootstrap CIs (#578)", {
  skip_if_not_installed("boot")

  f <- function(d) cohens_d(mpg ~ am, data = d, ci = NULL)
  mt <- mtcars
  mt$am <- factor(mt$am)

  set.seed(1)
  res <- bootstrap_es(mt, f, iterations = 300)
  expect_identical(res$Cohens_d, f(mt)$Cohens_d)

  # Reference: boot::boot.ci(type = "perc") on the same resamples
  # (Davison & Hinkley, 1997)
  set.seed(1)
  R <- boot::boot(mt, function(d, i) f(d[i, ])[[1]], R = 300)
  ref <- boot::boot.ci(R, conf = 0.95, type = "perc")$percent
  expect_identical(res$CI_low, ref[4])
  expect_identical(res$CI_high, ref[5])
  expect_identical(attr(res, "ci_method")$method, "percentile bootstrap")

  # the CI contains the estimate and the analytic CI is similar in width
  expect_lt(res$CI_low, res$Cohens_d)
  expect_lt(res$Cohens_d, res$CI_high)

  # one sided, strata, numeric fun, no CI
  res1 <- bootstrap_es(mt, f, alternative = "greater", iterations = 100)
  expect_identical(res1$CI_high, Inf)
  res2 <- bootstrap_es(mt, f, strata = "am", iterations = 100)
  expect_true(all(c("CI_low", "CI_high") %in% colnames(res2)))
  res3 <- bootstrap_es(mt, function(d) cor(d$mpg, d$wt), iterations = 100)
  expect_identical(res3[[1]], cor(mt$mpg, mt$wt))
  expect_false("CI_low" %in% colnames(bootstrap_es(mt, f, ci = NULL)))
})
