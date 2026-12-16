test_that("cohens_q", {
  # hand computation from the definition, q = atanh(r1) - atanh(r2)
  q <- cohens_q(0.5, 0.3, n1 = 100, n2 = 120)
  expect_equal(q$Cohens_q, 0.5493061 - 0.3095196, tolerance = 1e-6)

  # CI: q +/- z * sqrt(1 / (n1 - 3) + 1 / (n2 - 3)) (Cohen, 1988)
  se <- sqrt(1 / 97 + 1 / 117)
  expect_equal(q$CI_low, q$Cohens_q - qnorm(0.975) * se, tolerance = 1e-8)
  expect_equal(q$CI_high, q$Cohens_q + qnorm(0.975) * se, tolerance = 1e-8)
  expect_equal(q$CI_low, -0.02933, tolerance = 1e-3)
  expect_equal(q$CI_high, 0.50890, tolerance = 1e-3)

  # equals the z statistic of psych::r.test() (independent implementation)
  skip_if_not_installed("psych")
  z <- psych::r.test(n = 100, r12 = 0.5, r34 = 0.3, n2 = 120)$z
  expect_equal(q$Cohens_q / se, z, tolerance = 1e-6)
})

test_that("cohens_q: arguments", {
  # sign and vectorization
  q <- cohens_q(c(0.3, 0.5), c(0.5, 0.3), n1 = 50, n2 = 50)
  expect_identical(q$Cohens_q[1], -q$Cohens_q[2])
  expect_shape(q, nrow = 2L)

  # no CI without sample sizes or with ci = NULL
  expect_false("CI_low" %in% colnames(cohens_q(0.5, 0.3)))
  expect_false("CI_low" %in% colnames(cohens_q(0.5, 0.3, n1 = 50, n2 = 50, ci = NULL)))

  # one-sided CIs
  q1 <- cohens_q(0.5, 0.3, n1 = 100, n2 = 120, alternative = "greater")
  q2 <- cohens_q(0.5, 0.3, n1 = 100, n2 = 120, ci = 0.90)
  expect_equal(q1$CI_low, q2$CI_low, tolerance = 1e-8)
  expect_identical(q1$CI_high, Inf)

  expect_error(cohens_q(1, 0.3), "must be numeric")
  expect_error(cohens_q(0.5, NA), "must be numeric")
  expect_error(cohens_q(0.5, 0.3, n1 = 3, n2 = 50), "greater than 3")
})

test_that("interpret_cohens_q", {
  expect_identical(interpret_cohens_q(0.05)[1], "very small")
  expect_identical(
    interpret_cohens_q(c(0.1, -0.3, 0.5, 0.29))[1:4],
    c("small", "medium", "large", "small")
  )
  expect_identical(interpret_cohens_q(0.6, rules(0.5, c("A", "B")))[1], "B")
  expect_error(interpret_cohens_q(0.6, "DUPA"), "must be")
  expect_identical(
    as.character(interpret(cohens_q(0.9, 0.3), rules = "cohen1988")$Interpretation),
    "large"
  )
})
