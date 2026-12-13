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
