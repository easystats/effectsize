# Reference: frequency weights equal row replication (Agresti, 2013, Ch. 2).
rep_rows <- function(d, w) d[rep(seq_len(nrow(d)), w), , drop = FALSE]

test_that("weighted chi-square family equals replicated rows", {
  d <- data.frame(
    a = c("u", "u", "v", "v", "u", "v", "w", "w"),
    b = c("p", "q", "p", "q", "q", "q", "p", "q"),
    w = c(3, 1, 2, 5, 4, 2, 1, 6),
    stringsAsFactors = FALSE
  )
  r <- rep_rows(d, d$w)

  fs <- list(cramers_v, tschuprows_t, cohens_w, pearsons_c)
  for (f in fs) {
    expect_equal(
      f(d$a, d$b, weights = d$w),
      f(r$a, r$b),
      ignore_attr = TRUE
    )
  }

  # goodness of fit
  for (f in list(cohens_w, fei, pearsons_c)) {
    expect_equal(f(d$a, weights = d$w), f(table(r$a)), ignore_attr = TRUE)
  }
  expect_equal(
    fei(d$a, p = c(0.2, 0.3, 0.5), weights = d$w),
    fei(table(r$a), p = c(0.2, 0.3, 0.5)),
    ignore_attr = TRUE
  )

  # 2x2
  d2 <- d[d$a != "w", ]
  r2 <- rep_rows(d2, d2$w)
  for (f in list(phi, oddsratio, riskratio, cohens_h, arr, nnt)) {
    expect_equal(
      f(d2$a, d2$b, weights = d2$w),
      f(r2$a, r2$b),
      ignore_attr = TRUE
    )
  }
})

test_that("weighted Cramer's V worked example", {
  # xtabs(gear ~ am + cyl) as suggested in easystats/effectsize#388
  tab <- xtabs(gear ~ am + cyl, data = mtcars)
  chi2 <- unname(chisq.test(tab)$statistic)
  v <- sqrt(chi2 / (sum(tab) * (min(dim(tab)) - 1)))
  expect_equal(
    cramers_v(mtcars$am, mtcars$cyl, weights = mtcars$gear, adjust = FALSE)$Cramers_v,
    v,
    tolerance = 1e-8
  )
  expect_equal(chi2, 26.383, tolerance = 1e-4)
})

test_that("weights validation and defaults", {
  expect_error(phi(matrix(1:4, 2), weights = 1:4), "vectors")
  expect_error(phi(mtcars$am, mtcars$vs, weights = -1 * mtcars$gear), "non-negative")
  expect_error(phi(mtcars$am, mtcars$vs, weights = 1:3), "same length")
  expect_identical(
    cramers_v(mtcars$am, mtcars$cyl, weights = NULL),
    cramers_v(mtcars$am, mtcars$cyl)
  )
})

test_that("weighted d, g, delta equal replicated rows", {
  d <- data.frame(
    y = c(1.2, 3.4, 2.2, 5.1, 4.4, 6.3, 2.9, 3.8, 5.5, 4.1),
    g = rep(c("a", "b"), each = 5),
    w = c(1, 3, 2, 1, 2, 2, 1, 4, 1, 3),
    stringsAsFactors = FALSE
  )
  r <- rep_rows(d, d$w)

  for (pooled in c(TRUE, FALSE)) {
    expect_equal(
      cohens_d(y ~ g, data = d, weights = d$w, pooled_sd = pooled),
      cohens_d(y ~ g, data = r, pooled_sd = pooled),
      ignore_attr = TRUE
    )
    expect_equal(
      hedges_g(y ~ g, data = d, weights = "w", pooled_sd = pooled),
      hedges_g(y ~ g, data = r, pooled_sd = pooled),
      ignore_attr = TRUE
    )
  }
  expect_equal(
    glass_delta(y ~ g, data = d, weights = d$w),
    glass_delta(y ~ g, data = r),
    ignore_attr = TRUE
  )

  # one sample, paired
  expect_equal(
    cohens_d(d$y, weights = d$w),
    cohens_d(r$y),
    ignore_attr = TRUE
  )
  expect_equal(
    cohens_d(d$y[1:5], d$y[6:10], paired = TRUE, weights = d$w[1:5], verbose = FALSE),
    cohens_d(
      rep(d$y[1:5], d$w[1:5]),
      rep(d$y[6:10], d$w[1:5]),
      paired = TRUE,
      verbose = FALSE
    ),
    ignore_attr = TRUE
  )

  # worked example: weighted mean and variance by hand
  x <- c(1, 2, 4)
  w <- c(2, 1, 1)
  m <- sum(w * x) / sum(w)
  s <- sqrt(sum(w * (x - m)^2) / (sum(w) - 1))
  expect_equal(cohens_d(x, mu = 0, weights = w)$Cohens_d, m / s, tolerance = 1e-8)
  expect_error(cohens_d(x, c(1, 2, 3), weights = w), "grouping")
})

test_that("weights and `subset` drop the same rows", {
  d <- data.frame(
    y = c(1.2, 3.4, 2.2, 5.1, 4.4, 6.3, 2.9, 3.8, 5.5, 4.1),
    g = rep(c("a", "b"), each = 5),
    w = c(1, 3, 2, 1, 2, 2, 1, 4, 1, 3),
    s = rep(1:2, 5),
    stringsAsFactors = FALSE
  )
  r <- rep_rows(d, d$w)
  ref <- cohens_d(y ~ g, data = r, subset = s == 1)

  expect_equal(cohens_d(y ~ g, data = d, subset = s == 1, weights = d$w), ref, ignore_attr = TRUE)
  expect_equal(cohens_d(y ~ g, data = d, subset = s == 1, weights = "w"), ref, ignore_attr = TRUE)

  # missing values dropped by `na.action`
  d$y[3] <- NA
  r <- rep_rows(d, d$w)
  expect_equal(
    cohens_d(y ~ g, data = d, weights = "w", na.action = na.omit),
    cohens_d(y ~ g, data = r, na.action = na.omit),
    ignore_attr = TRUE
  )
})
