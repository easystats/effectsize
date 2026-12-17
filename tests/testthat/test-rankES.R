test_that("rank_biserial", {
  x <- c(5.1, 6.0, 7.2, 4.8, 6.5, 5.9, 7.0, 6.1, 5.5, 6.3)
  y <- c(4.9, 6.0, 6.5, 4.8, 6.8, 5.3, 6.1, 6.1, 5.9, 5.0)

  rRB1 <- rank_biserial(x, y, paired = TRUE)
  rRB2 <- rank_biserial(x - y)

  expect_equal(rRB1, rRB2, ignore_attr = TRUE)
  expect_equal(rRB1[[1]], 0.6428571, tolerance = 0.01)
  expect_equal(rRB1$CI_low, -0.06511553, tolerance = 0.01)
  expect_equal(rRB1$CI_high, 0.9203429, tolerance = 0.01)

  A <- c(48, 48, 77, 86, 85, 85, 16)
  B <- c(14, 34, 34, 77)
  expect_equal(rank_biserial(A, B)[[1]], 0.6071429, tolerance = 0.01)

  n <- floor(sqrt(.Machine$integer.max) + 1)
  x <- rnorm(n)
  y <- rnorm(n) + 0.2

  expect_error(rank_biserial(x, y), NA)
})


test_that("rank_biserial | ordered", {
  x <- rep(ordered(1:5), each = 3)
  x1 <- x[1:5]
  x2 <- x[6:15]

  expect_equal(
    rank_biserial(x1, x2),
    rank_biserial(as.numeric(x1), as.numeric(x2))
  )

  x1 <- ordered(as.numeric(x1))
  x2 <- ordered(as.numeric(x2))
  expect_error(rank_biserial(x1, x2), "levels")
})


test_that("rank_epsilon_squared", {
  x1 <- c(2.9, 3.0, 2.5, 2.6, 3.2) # normal subjects
  x2 <- c(3.8, 2.7, 4.0, 2.4) # with obstructive airway disease
  x3 <- c(2.8, 3.4, 3.7, 2.2, 2.0) # with asbestosis
  x <- c(x1, x2, x3)
  g <- factor(rep(1:3, c(5, 4, 5)))

  E <- rank_epsilon_squared(x, g)

  expect_equal(E[[1]], 0.05934066, tolerance = 0.01)
  expect_identical(E$CI_low, 0)
  expect_identical(E$CI_high, 1)
})


test_that("rank_eta_squared", {
  data("mtcars")
  E <- rank_eta_squared(mpg ~ cyl, data = mtcars)

  expect_equal(E[[1]], 0.82, tolerance = 0.01)
  expect_equal(E$CI_low, 0.3770912, tolerance = 1e-6)
  expect_identical(E$CI_high, 1)
})

test_that("kendalls_w", {
  M1 <- cbind(
    "Round Out" = c(5.4, 5.85, 5.2),
    "Narrow Angle" = c(5.5, 5.7, 5.6),
    "Wide Angle" = c(5.55, 5.75, 5.5)
  )

  W1 <- kendalls_w(M1)
  expect_equal(W1[[1]], 0.11111111, tolerance = 0.01)
  expect_identical(W1$CI_low, 0)
  expect_equal(W1$CI_high, 1, tolerance = 0.01)

  # Ties
  dat <- data.frame(
    pno = c(
      1L,
      1L,
      1L,
      1L,
      2L,
      2L,
      2L,
      2L,
      3L,
      3L,
      3L,
      3L,
      4L,
      4L,
      4L,
      4L,
      5L,
      5L,
      5L,
      5L,
      6L,
      6L,
      6L,
      6L,
      7L,
      7L,
      7L,
      7L,
      8L,
      8L,
      8L,
      8L,
      9L,
      9L,
      9L,
      9L,
      10L,
      10L,
      10L,
      10L
    ),
    condition = c(
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L,
      1L,
      1L,
      2L,
      2L
    ),
    congruency = c(
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L
    ),
    mrt = c(
      0.86,
      0.86,
      0.86,
      0.78,
      0.56,
      0.56,
      0.59,
      0.66,
      0.48,
      0.5,
      0.47,
      0.51,
      0.48,
      0.52,
      0.45,
      0.47,
      0.65,
      0.79,
      0.7,
      0.81,
      0.58,
      0.6,
      0.57,
      0.6,
      0.53,
      0.61,
      0.47,
      0.49,
      0.56,
      0.64,
      0.56,
      0.6,
      0.56,
      0.66,
      0.59,
      0.63,
      0.7,
      0.92,
      0.8,
      0.96
    )
  )
  dat

  W <- kendalls_w(
    mrt ~ interaction(condition, congruency) | pno,
    data = dat,
    verbose = FALSE
  )
  expect_equal(W[[1]], 0.4011, tolerance = 0.01)

  # singular ties
  m <- rbind(
    c(1, 2, 3, 4),
    c(7, 7, 7, 7), # THIS
    c(2, 3, 1, 4)
  )

  expect_warning(kendalls_w(m, ci = NULL), "contain ties")
  expect_warning(W <- kendalls_w(m, ci = NULL), "unique ranking")
  expect_equal(W[[1]], 0.4666667, tolerance = 0.001)
  expect_equal(
    kendalls_w(t(m), blocks_on_rows = FALSE, ci = NULL, verbose = FALSE)[[1]],
    W[[1]]
  )

  m[1, 1] <- NA
  warns <- capture_warnings(W1 <- kendalls_w(m, ci = NULL))
  expect_match(warns[1], "dropped")
  expect_equal(W1, kendalls_w(m[, -1], ci = NULL, verbose = FALSE))

  d <- data.frame(
    y = OrchardSprays$decrease,
    g = factor(OrchardSprays$treatment),
    b = factor(OrchardSprays$rowpos)
  )
  d_ordered <- d[order(d$b, d$g), ]

  w1 <- kendalls_w(
    tapply(d$y, list(d$b, d$g), identity),
    ci = NULL,
    verbose = FALSE
  )
  w2 <- kendalls_w(y ~ g | b, data = d_ordered, ci = NULL, verbose = FALSE)
  w3 <- kendalls_w(y ~ g | b, data = d, ci = NULL, verbose = FALSE)

  expect_identical(w2[[1]], w1[[1]])
  expect_identical(w3[[1]], w1[[1]])
})


test_that("rank CIs preserve the columns when the pivot is undefined", {
  d <- data.frame(x = 1:3, g = factor(1:3))
  E <- rank_eta_squared(x ~ g, data = d)
  expect_true(is.nan(E[[1]]))
  expect_true(is.na(E$CI_low))
  expect_identical(E$CI_high, 1)

  m <- cbind(1:5, 1:5, 1:5)
  expect_warning(kendalls_w(m), "contain ties")
  W <- kendalls_w(m, verbose = FALSE)
  expect_true(is.na(W$CI_low))
  expect_identical(W$CI_high, 1)

  reversal <- rbind(1:2, 2:1)
  W <- expect_no_warning(kendalls_w(reversal))
  expect_identical(W[[1]], 0)
  expect_true(is.na(W$CI_low))
  expect_identical(W$CI_high, 1)
})


test_that("rank_biserial(zeros = 'pratt') keeps zero differences (#502)", {
  # Pratt (1959): zeros are ranked, then get no signed rank.
  d <- subset(sleep, group == 1)$extra - subset(sleep, group == 2)$extra
  expect_identical(sum(d == 0), 1L)

  # default: zeros dropped, as wilcox.test() does
  expect_equal(
    rank_biserial(d, ci = NULL)[[1]],
    -1,
    tolerance = 1e-12
  )

  r <- rank(abs(d))
  expect_equal(r[d == 0], 1, tolerance = 1e-12)
  W_neg <- sum(r[d < 0])
  rb <- rank_biserial(d, zeros = "pratt")
  expect_equal(rb[[1]], -W_neg / (10 * 11 / 2), tolerance = 1e-12)
  expect_equal(rb[[1]], -54 / 55, tolerance = 1e-12)

  # 9 zeros and 2 positive differences
  z <- c(rep(0, 9), 1, 1)
  # ranks: zeros 5, ones 10.5; S = 66
  expect_equal(
    rank_biserial(z, zeros = "pratt", ci = NULL)[[1]],
    21 / 66,
    tolerance = 1e-12
  )

  # no zeros: identical
  x <- c(1.83, 0.50, 1.62, 2.48, 1.68, 1.88, 1.55, 3.06, 1.30)
  expect_equal(
    rank_biserial(x, zeros = "pratt")[[1]],
    rank_biserial(x)[[1]],
    tolerance = 1e-12
  )
})


# ncp CIs -----------------------------------------------------------------

test_that("kendalls_w uses the noncentral F pivot", {
  set.seed(2)
  n <- 4
  m <- 8
  x <- matrix(rnorm(m * n), m, n) + rep(c(0, 0.5, 1, 1.5), each = m)

  W <- kendalls_w(x, ci = NULL)[[1]]

  # identity: W = F / (F + m - 1) with F = (m - 1) W / (1 - W), and the
  # Friedman statistic is m (n - 1) W
  f <- (m - 1) * W / (1 - W)
  expect_equal(f / (f + m - 1), W, tolerance = 1e-10)
  expect_equal(
    unname(stats::friedman.test(x)$statistic),
    m * (n - 1) * W,
    tolerance = 1e-10
  )
  expect_equal(
    F_to_eta2(f, n - 1, (n - 1) * (m - 1), ci = NULL)[[1]],
    W,
    tolerance = 1e-10
  )

  W_ncp <- kendalls_w(x)
  expect_equal(W_ncp[[1]], W, tolerance = 1e-10)
  expect_identical(
    attr(W_ncp, "ci_method"),
    list(method = "ncp", distribution = "F")
  )
  expect_identical(attr(W_ncp, "alternative"), "greater")
  expect_identical(W_ncp$CI_high, 1)

  # same bounds as the F ncp inversion in the package
  df1 <- n - 1 - 2 / m
  df2 <- (m - 1) * df1
  lambda <- .get_ncp_F(f, df1, df2, 0.9)
  expect_equal(W_ncp$CI_low, lambda[1] / (lambda[1] + n * m), tolerance = 1e-10)

  W2 <- suppressWarnings(
    kendalls_w(x, alternative = "two.sided")
  )
  lambda2 <- .get_ncp_F(f, df1, df2, 0.95)
  expect_equal(W2$CI_low, lambda2[1] / (lambda2[1] + n * m), tolerance = 1e-10)
  expect_equal(W2$CI_high, lambda2[2] / (lambda2[2] + n * m), tolerance = 1e-10)
  expect_lt(W2$CI_low, W2$CI_high)
  expect_identical(
    kendalls_w(x, alternative = "less", verbose = FALSE)$CI_low,
    0
  )

  # warning for the interval with the undercovering upper limit
  expect_warning(
    kendalls_w(x, alternative = "two.sided"),
    "upper confidence limit"
  )
  expect_warning(
    kendalls_w(x, alternative = "less"),
    "upper confidence limit"
  )
  expect_no_warning(kendalls_w(x))
})

test_that("kendalls_w uses the tie-corrected point estimate in its interval", {
  set.seed(1)
  m <- matrix(round(rnorm(40) + rep(0:3, each = 10), 0), 10, 4)
  W <- kendalls_w(m, ci = NULL, verbose = FALSE)[[1]]
  W_ncp <- kendalls_w(m, verbose = FALSE)
  # the tie-corrected W is the point estimate
  expect_equal(W_ncp[[1]], W, tolerance = 1e-10)
  expect_lte(W_ncp$CI_low, W)

  expect_identical(kendalls_w(matrix(c(1, 2, 3, 1, 2, 3), 2, byrow = TRUE))$CI_low, 1)
})

test_that("rank epsilon and eta squared use the noncentral chi-squared pivot", {
  H <- unname(stats::kruskal.test(mpg ~ cyl, data = mtcars)$statistic)
  n <- nrow(mtcars)
  k <- 3

  E <- rank_epsilon_squared(mpg ~ cyl, data = mtcars)
  Eta <- rank_eta_squared(mpg ~ cyl, data = mtcars)

  lambda <- .get_ncp_chi(H, k - 1, 0.9)
  expect_equal(E[[1]], H / (n - 1), tolerance = 1e-10)
  expect_equal(E$CI_low, lambda[1] / (n - 1), tolerance = 1e-10)
  expect_identical(E$CI_high, 1)
  expect_equal(Eta$CI_low, lambda[1] / (n - k), tolerance = 1e-10)
  expect_identical(
    attr(E, "ci_method"),
    list(method = "ncp", distribution = "chisq")
  )

  E2 <- rank_epsilon_squared(
    mpg ~ cyl,
    data = mtcars,
    alternative = "two.sided"
  )
  expect_equal(E2$CI_high, min(1, .get_ncp_chi(H, k - 1, 0.95)[2] / (n - 1)), tolerance = 1e-10)
})


test_that("rank CIs no longer consume randomness or use iterations", {
  set.seed(42)
  seed <- .Random.seed
  W <- kendalls_w(rbind(c(1, 2, 3), c(3, 2, 1), c(1, 2, 3)))
  E <- rank_epsilon_squared(mpg ~ cyl, data = mtcars)
  H <- rank_eta_squared(mpg ~ cyl, data = mtcars)
  expect_identical(.Random.seed, seed)

  expect_warning(
    expect_identical(rank_epsilon_squared(mpg ~ cyl, data = mtcars, iterations = 10), E),
    "iterations.*deprecated"
  )
  expect_warning(
    expect_identical(rank_eta_squared(mpg ~ cyl, NULL, mtcars, 0.95, "greater", 10), H),
    "iterations.*deprecated"
  )
  expect_warning(
    expect_identical(kendalls_w(rbind(c(1, 2, 3), c(3, 2, 1), c(1, 2, 3)), iterations = 10), W),
    "iterations.*deprecated"
  )
})


test_that("rank intervals use the groups present in the Kruskal-Wallis test", {
  groups <- split(mtcars$mpg, mtcars$cyl)
  observed <- factor(mtcars$cyl, levels = c(4, 6, 8, 10))

  epsilon <- rank_epsilon_squared(mpg ~ cyl, data = mtcars)
  expect_equal(rank_epsilon_squared(groups), epsilon, tolerance = 1e-10)

  eta <- rank_eta_squared(mpg ~ cyl, data = mtcars)
  expect_equal(rank_eta_squared(groups), eta, tolerance = 1e-10)
  expect_equal(rank_eta_squared(mtcars$mpg, observed), eta, tolerance = 1e-10)
})
