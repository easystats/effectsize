test_that("rank_biserial", {
  x <- c(5.1, 6.0, 7.2, 4.8, 6.5, 5.9, 7.0, 6.1, 5.5, 6.3)
  y <- c(4.9, 6.0, 6.5, 4.8, 6.8, 5.3, 6.1, 6.1, 5.9, 5.0)

  rRB1 <- rank_biserial(x, y, paired = TRUE)
  rRB2 <- rank_biserial(x - y)

  expect_equal(rRB1, rRB2, ignore_attr = TRUE)
  expect_equal(rRB1[[1]], 0.6428571, tolerance = 0.01)
  expect_equal(rRB1$CI_low, -0.5263227, tolerance = 0.001)
  expect_equal(rRB1$CI_high, 0.9710914, tolerance = 0.001)

  A <- c(48, 48, 77, 86, 85, 85, 16)
  B <- c(14, 34, 34, 77)
  expect_equal(rank_biserial(A, B)[[1]], 0.6071429, tolerance = 0.01)

  n <- floor(sqrt(.Machine$integer.max) + 1)
  x <- rnorm(n)
  y <- rnorm(n) + 0.2

  expect_error(rank_biserial(x, y), NA)
})

test_that("rank_biserial CI | two samples | variance by hand", {
  # placements u = (0, .5, .75), v = (2/3, 2/3, 1/3, 0); p = 5/12
  # var(p) = var(u) / 3 + var(v) / 4 = 2 / 27
  x <- c(1, 4, 6)
  y <- c(2, 3, 5, 7)
  a <- 0.14583333 / 3
  b <- 0.10185185 / 4
  df <- (a + b)^2 / (a^2 / 2 + b^2 / 3)
  r <- 2 * 5 / 12 - 1
  se <- 2 * sqrt(2 / 27)
  expected <- tanh(atanh(r) + c(-1, 1) * qt(0.975, df) * se / (1 - r^2))

  rb <- rank_biserial(x, y)
  expect_equal(rb[[1]], r, tolerance = 1e-8)
  expect_equal(c(rb$CI_low, rb$CI_high), expected, tolerance = 1e-5)
  expect_equal(c(rb$CI_low, rb$CI_high), c(-0.9395696, 0.8848953), tolerance = 1e-6)
})


test_that("rank_biserial CI | paired | variance by hand", {
  # Walsh averages i != j: signs (+, 0, +, +, +, +); h = (5/6, 1, 5/6, 1)
  # var(h) = 1 / 108, Hajek var(r) = 16 / (108 * 4); r = 0.7 (includes i = j)
  d <- c(1, 2, -1, 3)
  rb <- rank_biserial(d)
  expect_equal(rb[[1]], 0.7)

  # jackknife variance = Hajek variance * ((n - 1) / (n - 2))^2 = 2.25 / 432
  se <- 4 * sqrt(2.25 / 432)
  expected <- tanh(atanh(0.7) + c(-1, 1) * qt(0.975, 3) * se / (1 - 0.7^2))
  expect_equal(c(rb$CI_low, rb$CI_high), expected, tolerance = 1e-8)
  expect_equal(c(rb$CI_low, rb$CI_high), c(-0.7324805, 0.9904285), tolerance = 1e-6)
})


test_that("rank_biserial CI | reference values (Brunner-Munzel)", {
  # SE and df from brunnermunzel::brunnermunzel.test(); the SE also equals the
  # DeLong SE of pROC::ci.auc(method = "delong").
  ref <- function(x, y, se, df) {
    r <- 2 * mean(outer(x, y, function(a, b) (a > b) + 0.5 * (a == b))) - 1
    tanh(atanh(r) + c(-1, 1) * qt(0.975, df) * 2 * se / (1 - r^2))
  }

  x <- mtcars$mpg[mtcars$am == 1]
  y <- mtcars$mpg[mtcars$am == 0]
  rb <- rank_biserial(x, y)
  expect_equal(rb[[1]], 2 * 0.8299595142 - 1, tolerance = 1e-8)
  expect_equal(
    c(rb$CI_low, rb$CI_high),
    ref(x, y, 0.07735837015, 20.8930758),
    tolerance = 1e-7
  )
  expect_equal(c(rb$CI_low, rb$CI_high), c(0.2189225, 0.8770446), tolerance = 1e-6)

  # with ties
  x <- c(1, 2, 2, 3, 3, 3, 4, 5, 5)
  y <- c(1, 1, 2, 2, 3, 4, 4)
  rb <- rank_biserial(x, y)
  expect_equal(
    c(rb$CI_low, rb$CI_high),
    ref(x, y, 0.1447733043, 12.88700496),
    tolerance = 1e-7
  )
  expect_equal(c(rb$CI_low, rb$CI_high), c(-0.3695002, 0.7511683), tolerance = 1e-6)
})


test_that("rank_biserial CI | one sided, separation, ties, zeros", {
  x <- c(5.1, 6.0, 7.2, 4.8, 6.5, 5.9, 7.0, 6.1, 5.5, 6.3)
  y <- c(4.9, 6.0, 6.5, 4.8, 6.8, 5.3, 6.1, 6.1, 5.9, 5.0)
  x2 <- c(3, 5, 4, 9, 8, 7, 6)
  y2 <- c(1, 2.5, 4.5, 3.5, 6.5, 2)

  # one sided bounds are the bounds of the two sided 90% CI
  for (args in list(list(x, y, paired = TRUE), list(x2, y2))) {
    two <- do.call(rank_biserial, c(args, ci = 0.9))
    gr <- do.call(rank_biserial, c(args, alternative = "greater"))
    le <- do.call(rank_biserial, c(args, alternative = "less"))
    expect_equal(gr$CI_low, two$CI_low)
    expect_equal(gr$CI_high, 1)
    expect_equal(le$CI_low, -1)
    expect_equal(le$CI_high, two$CI_high)
  }

  # complete separation: finite lower bound, no degenerate interval
  rb <- rank_biserial(c(5, 6, 7, 8), c(1, 2, 3, 4))
  expect_equal(rb[[1]], 1)
  expect_true(rb$CI_low > -1 && rb$CI_low < 1)
  expect_equal(rb$CI_high, 1)
  rb <- rank_biserial(c(1, 2, 3, 4), c(5, 6, 7, 8))
  expect_equal(rb$CI_low, -1)
  expect_true(rb$CI_high > -1 && rb$CI_high < 1)
  rb <- rank_biserial(c(1, 2, 3, 4, 5.5, 6))
  expect_true(rb$CI_low > -1 && rb$CI_low < 1)

  # all values tied
  rb <- rank_biserial(c(1, 1, 1), c(1, 1, 1, 1))
  expect_equal(rb[[1]], 0)
  expect_true(is.finite(rb$CI_low) && is.finite(rb$CI_high))
  expect_true(rb$CI_low < 0 && rb$CI_high > 0)

  # paired: zero differences are dropped, as for the estimate
  d <- c(1, 0, 2, -1, 0, 3, 0.5, 2.5)
  expect_equal(
    rank_biserial(d, verbose = FALSE),
    rank_biserial(d[d != 0], verbose = FALSE)
  )
  # no non-zero differences
  rb <- rank_biserial(c(0, 0, 0), verbose = FALSE)
  expect_true(is.na(rb$CI_low))

  # the CI contains the estimate
  set.seed(1)
  for (i in 1:50) {
    n1 <- sample(3:15, 1)
    n2 <- sample(3:15, 1)
    a <- round(rnorm(n1, runif(1, 0, 2)))
    b <- round(rnorm(n2))
    rb <- rank_biserial(a, b, verbose = FALSE)
    expect_true(rb$CI_low <= rb[[1]] && rb$CI_high >= rb[[1]])
    rb <- rank_biserial(a, verbose = FALSE)
    if (!is.na(rb$CI_low)) {
      expect_true(rb$CI_low <= rb[[1]] && rb$CI_high >= rb[[1]])
    }
  }
})


test_that("transformed CLES inherit the rank-biserial CI", {
  x <- c(5, 6, 7, 8, 9)
  y <- c(1, 2, 3, 4, 6)
  rb <- rank_biserial(x, y)
  expect_equal(
    unlist(p_superiority(x, y, parametric = FALSE)[c(2, 3, 4)]),
    unlist(c(CI = 0.95, rb_to_p_superiority(rb)[c("CI_low", "CI_high")])),
    ignore_attr = TRUE
  )
  expect_equal(vd_a(x, y, parametric = FALSE)$CI_low, (rb$CI_low + 1) / 2)
  expect_equal(
    wmw_odds(x, y, parametric = FALSE)$CI_high,
    ((rb$CI_high + 1) / 2) / (1 - (rb$CI_high + 1) / 2)
  )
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


test_that("rank_biserial CIs use the same zeros as the estimate", {
  d_sleep <- subset(sleep, group == 1)$extra - subset(sleep, group == 2)$extra
  d_mix <- c(1, 0, 2, -1, 0, 3, 0.5, 2.5, -0.3, 0, 1.7)
  d_small <- c(0, 0, 1, 2)
  set.seed(1)
  d_int <- round(rnorm(40, 0.4), 0)
  expect_true(any(d_int == 0))

  # CI from a leave-one-out recomputation of the U-statistic
  u_stat <- function(d) {
    S <- sign(outer(d, d, "+"))
    diag(S) <- NA
    mean(S, na.rm = TRUE)
  }
  jackknife_ci <- function(d, r, level = 0.95) {
    n <- length(d)
    u <- vapply(seq_len(n), function(i) u_stat(d[-i]), numeric(1))
    se <- sqrt((n - 1) / n * sum((u - mean(u))^2))
    tanh(atanh(r) + c(-1, 1) * stats::qt((1 + level) / 2, n - 1) * se / (1 - r^2))
  }

  for (d in list(d_sleep, d_mix, d_small, d_int)) {
    for (zeros in c("drop", "pratt")) {
      for (alt in c("two.sided", "greater", "less")) {
        rb <- rank_biserial(d, zeros = zeros, alternative = alt, verbose = FALSE)
        expect_lte(rb$CI_low, rb[[1]] + 1e-12)
        expect_gte(rb$CI_high, rb[[1]] - 1e-12)
        expect_gte(rb$CI_low, -1)
        expect_lte(rb$CI_high, 1)
      }
    }
  }

  # CI uses the data of the estimate: dropped zeros are not counted,
  # kept zeros are.
  for (d in list(d_mix, d_int)) {
    nz <- d[d != 0]
    rb_drop <- rank_biserial(d, zeros = "drop", verbose = FALSE)
    rb_pratt <- rank_biserial(d, zeros = "pratt", verbose = FALSE)
    expect_identical(rb_drop, rank_biserial(nz, verbose = FALSE))
    expect_equal(
      c(rb_drop$CI_low, rb_drop$CI_high),
      jackknife_ci(nz, rb_drop[[1]]),
      tolerance = 1e-8
    )
    expect_equal(
      c(rb_pratt$CI_low, rb_pratt$CI_high),
      jackknife_ci(d, rb_pratt[[1]]),
      tolerance = 1e-8
    )
    expect_false(isTRUE(all.equal(rb_drop$CI_low, rb_pratt$CI_low)))
  }

  # paired input gives the same as differences, mu shifts the zeros
  x <- c(5, 6, 7, 8, 9, 4, 6.5)
  y <- c(5, 6, 6, 9, 7, 4, 6)
  for (zeros in c("drop", "pratt")) {
    expect_equal(
      rank_biserial(x, y, paired = TRUE, zeros = zeros, verbose = FALSE),
      rank_biserial(x - y, zeros = zeros, verbose = FALSE),
      ignore_attr = TRUE
    )
    expect_equal(
      rank_biserial(x, y, paired = TRUE, mu = 1, zeros = zeros, verbose = FALSE),
      rank_biserial(x - y, mu = 1, zeros = zeros, verbose = FALSE),
      ignore_attr = TRUE
    )
  }

  # no zero differences: all options agree
  nz <- c(1, -2, 3, 0.5, 2.5, -1.2, 4)
  expect_identical(
    rank_biserial(nz, zeros = "pratt"),
    rank_biserial(nz, zeros = "drop")
  )

  # Wilson fallback (zero variance, n = 3 or all nonzero differences equal)
  for (d in list(c(0, 1, 1), c(0, 1))) {
    for (zeros in c("drop", "pratt")) {
      rb <- rank_biserial(d, zeros = zeros, verbose = FALSE)
      expect_gte(rb$CI_low, -1)
      expect_lte(rb$CI_high, 1)
      expect_lte(rb$CI_low, rb[[1]])
      expect_gte(rb$CI_high, rb[[1]])
    }
  }

  # independent samples ignore zeros
  expect_identical(
    rank_biserial(c(1, 2, 2, 5, 6), c(2, 3, 4, 4), zeros = "pratt"),
    rank_biserial(c(1, 2, 2, 5, 6), c(2, 3, 4, 4), zeros = "drop")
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

  expect_identical(
    kendalls_w(matrix(c(1, 2, 3, 1, 2, 3), 2, byrow = TRUE))$CI_low,
    1
  )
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
  expect_equal(
    E2$CI_high,
    min(1, .get_ncp_chi(H, k - 1, 0.95)[2] / (n - 1)),
    tolerance = 1e-10
  )
})


test_that("rank CIs no longer consume randomness or use iterations", {
  set.seed(42)
  seed <- .Random.seed
  W <- kendalls_w(rbind(c(1, 2, 3), c(3, 2, 1), c(1, 2, 3)))
  E <- rank_epsilon_squared(mpg ~ cyl, data = mtcars)
  H <- rank_eta_squared(mpg ~ cyl, data = mtcars)
  expect_identical(.Random.seed, seed)

  expect_warning(
    expect_identical(
      rank_epsilon_squared(mpg ~ cyl, data = mtcars, iterations = 10),
      E
    ),
    "iterations.*deprecated"
  )
  expect_warning(
    expect_identical(
      kendalls_w(rbind(c(1, 2, 3), c(3, 2, 1), c(1, 2, 3)), iterations = 10),
      W
    ),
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
