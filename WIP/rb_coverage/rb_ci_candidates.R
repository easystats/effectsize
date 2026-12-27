# Candidate CIs for the rank-biserial correlation (effectsize#500).
# Sourced by rb_coverage.R and validate_ref.R. All functions return c(low, high)
# on the r = 2 * p - 1 scale for a two-sided interval with level `conf`.
#
# Two samples (x, y): p = P(X > Y) + 0.5 P(X = Y), estimated by the
# Mann-Whitney statistic divided by n1 * n2.
#   A  current effectsize method (Fisher z, SE under H0).
#   B  Fisher z (= logit(p) / 2) with the Brunner-Munzel placement variance,
#      normal quantile (Brunner & Munzel, 2000; Neubert & Brunner, 2007).
#   C  B with a t quantile and the Brunner-Munzel Satterthwaite df.
#   D  Newcombe (2006, Stat Med 25:559, method 5): score-type interval with the
#      Hanley-McNeil variance in which n1 - 1 and n2 - 1 are replaced by
#      (n1 + n2) / 2 - 1.
# B and C fall back to D when the variance estimate is zero (complete
# separation or all values tied).
#
# One sample / paired (D = x - y - mu, zeros dropped as in rank_biserial()):
# r is the sum over Walsh averages i <= j of sign(D_i + D_j) divided by
# n (n + 1) / 2.
#   A  current effectsize method.
#   B  Fisher z with the Hajek-projection variance of the U-statistic
#      (Hoeffding, 1948; Lee, 1990): Var(theta) = 4 Var(h) / n.
#   C  B with a t quantile (n - 1 df).
#   D  C with the jackknife variance, Hajek variance * ((n - 1) / (n - 2))^2.
# B and C fall back to a Wilson score interval for theta with n observations
# when the variance estimate is zero.

# Two samples ----------------------------------------------------------

rb2_parts <- function(x, y) {
  n1 <- length(x)
  n2 <- length(y)
  R12 <- rank(c(x, y))
  u <- (R12[seq_len(n1)] - rank(x)) / n2
  v <- 1 - (R12[n1 + seq_len(n2)] - rank(y)) / n1
  list(p = mean(u), u = u, v = v, n1 = n1, n2 = n2)
}

.fisher_ci <- function(r, se_r, crit) {
  tanh(atanh(r) + c(-1, 1) * crit * se_r / (1 - r^2))
}

rb2_ci_A <- function(P, conf) {
  r <- 2 * P$p - 1
  se <- sqrt((P$n1 + P$n2 + 1) / (3 * P$n1 * P$n2))
  tanh(atanh(r) + c(-1, 1) * stats::qnorm(1 - (1 - conf) / 2) * se)
}

# Newcombe (2006) method 5, solved for p, returned on the r scale.
newcombe_var <- function(th, n1, n2) {
  m <- (n1 + n2) / 2 - 1
  th * (1 - th) / (n1 * n2) * (1 + m * (1 - th) / (2 - th) + m * th / (1 + th))
}

rb2_ci_D <- function(P, conf) {
  p <- P$p
  z2 <- stats::qnorm(1 - (1 - conf) / 2)^2
  g <- function(th) (p - th)^2 - z2 * newcombe_var(th, P$n1, P$n2)
  # g(p) = 0 at p = 0 or 1, so keep the search interval off that trivial root
  eps <- 1e-9
  lo <- if (p <= 0) 0 else stats::uniroot(g, c(0, min(p, 1 - eps)), tol = 1e-12)$root
  hi <- if (p >= 1) 1 else stats::uniroot(g, c(max(p, eps), 1), tol = 1e-12)$root
  2 * c(lo, hi) - 1
}

# BM variance components of p-hat; returns c(a, b, df).
rb2_bm_var <- function(P) {
  a <- stats::var(P$u) / P$n1
  b <- stats::var(P$v) / P$n2
  df <- (a + b)^2 / (a^2 / (P$n1 - 1) + b^2 / (P$n2 - 1))
  c(a = a, b = b, df = df)
}

rb2_ci_BC <- function(P, conf, t = FALSE) {
  vv <- rb2_bm_var(P)
  s2 <- vv[["a"]] + vv[["b"]]
  if (!is.finite(s2) || s2 <= 0) {
    return(rb2_ci_D(P, conf))
  }
  r <- 2 * P$p - 1
  q <- 1 - (1 - conf) / 2
  crit <- if (t) stats::qt(q, vv[["df"]]) else stats::qnorm(q)
  .fisher_ci(r, 2 * sqrt(s2), crit)
}

# One sample / paired --------------------------------------------------

# Returns NULL when no non-zero differences remain.
rb1_parts <- function(d) {
  d <- d[!is.na(d) & d != 0]
  n <- length(d)
  if (n == 0L) {
    return(NULL)
  }
  S <- sign(outer(d, d, "+"))
  # package estimator: i <= j; h_i: j != i with zeros counted 0.5 (here none
  # are tied at 0 unless d_i = -d_j, which sign() maps to 0, as 0.5 in theta)
  r <- (sum(S[upper.tri(S)]) + sum(sign(d))) / (n * (n + 1) / 2)
  diag(S) <- NA
  h <- (rowMeans(S, na.rm = TRUE) + 1) / 2
  list(r = r, h = if (n > 1) h else NA_real_, n = n)
}

rb1_ci_A <- function(P, conf) {
  nd <- P$n
  maxw <- (nd^2 + nd) / 2
  se <- sqrt((2 * nd^3 + 3 * nd^2 + nd) / 6) / maxw
  tanh(atanh(P$r) + c(-1, 1) * stats::qnorm(1 - (1 - conf) / 2) * se)
}

wilson_ci <- function(p, n, conf) {
  z2 <- stats::qnorm(1 - (1 - conf) / 2)^2
  ctr <- (p + z2 / (2 * n)) / (1 + z2 / n)
  hw <- sqrt(p * (1 - p) / n + z2 / (4 * n^2)) * sqrt(z2) / (1 + z2 / n)
  c(ctr - hw, ctr + hw)
}

rb1_ci_BC <- function(P, conf, t = FALSE, jack = FALSE) {
  n <- P$n
  s2 <- if (n > 1) stats::var(P$h) / n else NA_real_
  # jackknife variance of the U-statistic = Hajek variance * ((n - 1) / (n - 2))^2
  if (jack) s2 <- if (n > 2) s2 * ((n - 1) / (n - 2))^2 else NA_real_
  if (!is.finite(s2) || s2 <= 0) {
    return(pmin(1, pmax(-1, 2 * wilson_ci((P$r + 1) / 2, n, conf) - 1)))
  }
  q <- 1 - (1 - conf) / 2
  crit <- if (t) stats::qt(q, n - 1) else stats::qnorm(q)
  .fisher_ci(P$r, 4 * sqrt(s2), crit)
}
