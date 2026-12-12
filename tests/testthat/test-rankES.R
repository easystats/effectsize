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
  skip_if_not_installed("boot")
  skip_if_not_installed("base", minimum_version = "3.6.1")
  x1 <- c(2.9, 3.0, 2.5, 2.6, 3.2) # normal subjects
  x2 <- c(3.8, 2.7, 4.0, 2.4) # with obstructive airway disease
  x3 <- c(2.8, 3.4, 3.7, 2.2, 2.0) # with asbestosis
  x <- c(x1, x2, x3)
  g <- factor(rep(1:3, c(5, 4, 5)))

  set.seed(1)
  E <- rank_epsilon_squared(x, g)

  expect_equal(E[[1]], 0.05934066, tolerance = 0.01)
  expect_equal(E$CI_low, 0.01726463, tolerance = 0.01)
  expect_equal(E$CI_high, 1)
})


test_that("rank_eta_squared", {
  skip_if_not_installed("boot")
  skip_if_not_installed("base", minimum_version = "3.6.1")

  set.seed(1)
  data("mtcars")
  E <- rank_eta_squared(mpg ~ cyl, data = mtcars)

  expect_equal(E[[1]], 0.82, tolerance = 0.01)
  expect_equal(E$CI_low, 0.78, tolerance = 0.01)
  expect_equal(E$CI_high, 1)
})

test_that("kendalls_w", {
  skip_if_not_installed("boot")
  skip_if_not_installed("base", minimum_version = "3.6.1")
  M1 <- cbind(
    "Round Out" = c(5.4, 5.85, 5.2),
    "Narrow Angle" = c(5.5, 5.7, 5.6),
    "Wide Angle" = c(5.55, 5.75, 5.5)
  )

  set.seed(1)
  W1 <- kendalls_w(M1)
  expect_equal(W1[[1]], 0.11111111, tolerance = 0.01)
  expect_equal(W1$CI_low, 0.11111111, tolerance = 0.01)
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


test_that("bootstrap CIs with constant or NA estimates (report#454)", {
  skip_if_not_installed("boot")

  d <- data.frame(
    x = c(1, 1, 1, 2, 2, 2, 3, 3, 3),
    g = factor(rep(c("a", "b", "c"), each = 3))
  )
  set.seed(1)
  E <- rank_epsilon_squared(x ~ g, data = d, ci = 0.95)
  expect_equal(E$CI_low, 1, tolerance = 1e-10)
  expect_equal(E$CI_high, 1, tolerance = 1e-10)

  m <- cbind(1:5, 1:5, 1:5)
  expect_warning(
    expect_warning(kendalls_w(m, ci = 0.95), regexp = "ties"),
    regexp = "NA"
  )
  W <- suppressWarnings(kendalls_w(m, ci = 0.95))
  expect_true(is.na(W$CI_low))
})


# ncp CIs -----------------------------------------------------------------

test_that("kendalls_w | ci_method = 'ncp'", {
  set.seed(2)
  n <- 4
  m <- 8
  x <- matrix(rnorm(m * n), m, n) + rep(c(0, 0.5, 1, 1.5), each = m)

  W <- kendalls_w(x, ci = NULL)[[1]]

  # identity: W = F / (F + m - 1) with F = (m - 1) W / (1 - W), and the
  # Friedman statistic is m (n - 1) W
  f <- (m - 1) * W / (1 - W)
  expect_equal(f / (f + m - 1), W)
  expect_equal(
    unname(stats::friedman.test(x)$statistic),
    m * (n - 1) * W
  )
  expect_equal(
    F_to_eta2(f, n - 1, (n - 1) * (m - 1), ci = NULL)[[1]],
    W
  )

  W_ncp <- kendalls_w(x, ci_method = "ncp")
  expect_equal(W_ncp[[1]], W)
  expect_identical(
    attr(W_ncp, "ci_method"),
    list(method = "ncp", distribution = "F")
  )
  expect_identical(attr(W_ncp, "alternative"), "greater")
  expect_equal(W_ncp$CI_high, 1)

  # same bounds as the F ncp inversion in the package
  df1 <- n - 1 - 2 / m
  df2 <- (m - 1) * df1
  lambda <- .get_ncp_F(f, df1, df2, 0.9)
  expect_equal(W_ncp$CI_low, lambda[1] / (lambda[1] + n * m))

  W2 <- suppressWarnings(
    kendalls_w(x, ci_method = "ncp", alternative = "two.sided")
  )
  lambda2 <- .get_ncp_F(f, df1, df2, 0.95)
  expect_equal(W2$CI_low, lambda2[1] / (lambda2[1] + n * m))
  expect_equal(W2$CI_high, lambda2[2] / (lambda2[2] + n * m))
  expect_lt(W2$CI_low, W2$CI_high)
  expect_identical(
    kendalls_w(x, ci_method = "ncp", alternative = "less", verbose = FALSE)$CI_low,
    0
  )

  # warning for the interval with the undercovering upper limit
  expect_warning(
    kendalls_w(x, ci_method = "ncp", alternative = "two.sided"),
    "undercovers"
  )
  expect_warning(
    kendalls_w(x, ci_method = "ncp", alternative = "less"),
    "undercovers"
  )
  expect_no_warning(kendalls_w(x, ci_method = "ncp"))
})

test_that("kendalls_w | ci_method = 'ncp' | ties and bootstrap path", {
  skip_if_not_installed("boot")
  set.seed(1)
  m <- matrix(round(rnorm(40) + rep(0:3, each = 10), 0), 10, 4)
  W <- kendalls_w(m, ci = NULL, verbose = FALSE)[[1]]
  W_ncp <- kendalls_w(m, ci_method = "ncp", verbose = FALSE)
  # the tie-corrected W is the point estimate
  expect_equal(W_ncp[[1]], W)
  expect_lte(W_ncp$CI_low, W)

  # default is unchanged
  set.seed(3)
  b1 <- kendalls_w(m, verbose = FALSE)
  set.seed(3)
  b2 <- kendalls_w(m, ci_method = "bootstrap", verbose = FALSE)
  expect_equal(b1, b2)
  expect_identical(attr(b1, "ci_method")$method, "percentile bootstrap")

  expect_error(kendalls_w(m, ci_method = "foo"), "arg")
  expect_equal(kendalls_w(matrix(c(1, 2, 3, 1, 2, 3), 2, byrow = TRUE), ci_method = "ncp")$CI_low, 1)
})

test_that("rank_epsilon_squared / rank_eta_squared | ci_method = 'ncp'", {
  H <- unname(stats::kruskal.test(mpg ~ cyl, data = mtcars)$statistic)
  n <- nrow(mtcars)
  k <- 3

  E <- rank_epsilon_squared(mpg ~ cyl, data = mtcars, ci_method = "ncp")
  Eta <- rank_eta_squared(mpg ~ cyl, data = mtcars, ci_method = "ncp")

  lambda <- .get_ncp_chi(H, k - 1, 0.9)
  expect_equal(E[[1]], H / (n - 1))
  expect_equal(E$CI_low, lambda[1] / (n - 1))
  expect_equal(E$CI_high, 1)
  expect_equal(Eta$CI_low, lambda[1] / (n - k))
  expect_identical(
    attr(E, "ci_method"),
    list(method = "ncp", distribution = "chisq")
  )

  E2 <- rank_epsilon_squared(
    mpg ~ cyl,
    data = mtcars,
    ci_method = "ncp",
    alternative = "two.sided"
  )
  expect_equal(E2$CI_high, min(1, .get_ncp_chi(H, k - 1, 0.95)[2] / (n - 1)))

  expect_error(rank_epsilon_squared(mpg ~ cyl, data = mtcars, ci_method = "foo"), "arg")
  expect_error(rank_eta_squared(mpg ~ cyl, data = mtcars, ci_method = 1), "arg")

  skip_if_not_installed("boot")
  set.seed(1)
  b1 <- rank_epsilon_squared(mpg ~ cyl, data = mtcars)
  set.seed(1)
  b2 <- rank_epsilon_squared(mpg ~ cyl, data = mtcars, ci_method = "bootstrap")
  expect_equal(b1, b2)
})

test_that(".get_ncp_F() / .get_ncp_chi() bounds satisfy their definition", {
  # optim() alone left the lower bound at tail probability 0.931 instead of 0.95
  f <- 4.066534
  df1 <- 3.875
  df2 <- 58.125
  for (lvl in c(0.9, 0.95)) {
    probs <- c((1 - lvl) / 2, 1 - (1 - lvl) / 2)
    lambda <- .get_ncp_F(f, df1, df2, lvl)
    expect_equal(stats::pf(f, df1, df2, ncp = lambda[1]), probs[2], tolerance = 1e-5)
    expect_equal(stats::pf(f, df1, df2, ncp = lambda[2]), probs[1], tolerance = 1e-5)
    lambda <- .get_ncp_chi(11.5, 2, lvl)
    expect_equal(stats::pchisq(11.5, 2, ncp = lambda[1]), probs[2], tolerance = 1e-5)
    expect_equal(stats::pchisq(11.5, 2, ncp = lambda[2]), probs[1], tolerance = 1e-5)
  }
})
