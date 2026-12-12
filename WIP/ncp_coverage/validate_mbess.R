# Compares the noncentrality bounds used by kendalls_w(ci_method = "ncp") and
# rank_epsilon_squared() / rank_eta_squared(ci_method = "ncp") with the
# independent solvers MBESS::conf.limits.ncf() and
# MBESS::conf.limits.nc.chisq(). MBESS is not a dependency of effectsize.
# Run from the package root: Rscript WIP/ncp_coverage/validate_mbess.R
if (nzchar(Sys.getenv("RLIB"))) .libPaths(c(Sys.getenv("RLIB"), .libPaths()))
stopifnot(requireNamespace("MBESS", quietly = TRUE))
suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

set.seed(1)
level <- 0.9 # one-sided 95 %, as in the default interval
res <- NULL

# Kendall's W: random data, ncp bounds mapped to W
for (i in 1:30) {
  n <- sample(3:8, 1)
  m <- sample(6:20, 1)
  x <- matrix(rnorm(n * m), m, n) + rep(seq(0, 1.5, length.out = n), each = m)
  W <- effectsize:::.kendalls_w(x, verbose = FALSE)
  f <- (m - 1) * W / (1 - W)
  df1 <- n - 1 - 2 / m
  df2 <- (m - 1) * df1
  ci <- effectsize:::.kendalls_w_ncp_ci(W, n, m, 0.95, "greater")$CI_low
  lim <- MBESS::conf.limits.ncf(f, level, df1, df2)$Lower.Limit
  if (!is.null(lim) && !is.na(lim)) {
    res <- rbind(res, data.frame(what = "kendalls_w", diff = abs(ci - lim / (lim + n * m))))
  }
}

# Rank epsilon / eta squared: random Kruskal-Wallis data
for (i in 1:30) {
  k <- sample(2:5, 1)
  ng <- sample(6:30, 1)
  d <- data.frame(
    x = rnorm(k * ng) + rep(seq(0, 1, length.out = k), each = ng),
    groups = factor(rep(seq_len(k), each = ng))
  )
  H <- unname(kruskal.test(d$x, d$groups)$statistic)
  n <- nrow(d)
  lim <- MBESS::conf.limits.nc.chisq(H, level, k - 1)$Lower.Limit
  if (is.null(lim) || is.na(lim)) next
  e <- effectsize:::.kruskal_ncp_ci(d, "epsilon", 0.95, "greater")$CI_low
  h <- effectsize:::.kruskal_ncp_ci(d, "eta", 0.95, "greater")$CI_low
  res <- rbind(
    res,
    data.frame(what = "rank_epsilon_squared", diff = abs(e - lim / (n - 1))),
    data.frame(what = "rank_eta_squared", diff = abs(h - lim / (n - k)))
  )
}
print(aggregate(diff ~ what, res, function(x) c(n = length(x), max = max(x))))
