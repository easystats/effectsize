# Validate the candidate CIs of rb_ci_candidates.R against CRAN packages.
# Packages (not in DESCRIPTION): brunnermunzel, nparcomp, pROC.
# Run from the package root:  Rscript WIP/rb_coverage/validate_ref.R
# Optional: RLIB=<library holding the three packages>.
args0 <- commandArgs(FALSE)
here <- dirname(sub("^--file=", "", args0[grep("^--file=", args0)]))
if (nzchar(Sys.getenv("RLIB"))) .libPaths(c(Sys.getenv("RLIB"), .libPaths()))
source(file.path(here, "rb_ci_candidates.R"))
suppressMessages({
  library(brunnermunzel)
  library(nparcomp)
  library(pROC)
})

set.seed(1)
cases <- list(
  list(x = rnorm(12), y = rnorm(15, 0.5)),
  list(x = rnorm(30, 1), y = rnorm(9)),
  list(x = rexp(20), y = rexp(25, 2)),
  list(x = sample(1:5, 20, TRUE), y = sample(2:6, 17, TRUE)),
  list(x = rnorm(40, 0.4), y = rnorm(40))
)
rows <- lapply(cases, function(cs) {
  x <- cs$x
  y <- cs$y
  P <- rb2_parts(x, y)
  vv <- rb2_bm_var(P)
  se <- sqrt(vv[["a"]] + vv[["b"]])
  # brunnermunzel: CI for P(Y < X) + 0.5 P(Y = X) = p, identity scale, t quantile
  bm <- brunnermunzel.test(y, x, alpha = 0.05)
  ci_bm <- unname(bm$conf.int)
  ci_mine <- P$p + c(-1, 1) * qt(0.975, vv[["df"]]) * se
  # nparcomp: relative effect of group 2 vs 1 = P(X < Y) + 0.5 P(X = Y), logit CI
  # (nparcomp rounds its output to 3 digits)
  dat <- data.frame(v = c(x, y), g = factor(rep(c("x", "y"), c(length(x), length(y)))))
  np <- npar.t.test(v ~ g, data = dat, method = "logit", info = FALSE)$Analysis
  ci_B <- (rb2_ci_BC(P, 0.95, FALSE) + 1) / 2 # CI for P(X > Y)
  ci_np <- 1 - c(np$Upper, np$Lower)
  # pROC DeLong: AUC = P(X > Y) + 0.5 P(X = Y), cases x, controls y
  ro <- roc(response = rep(c(1, 0), c(length(x), length(y))), predictor = c(x, y), direction = "<", quiet = TRUE)
  ci_dl <- as.numeric(ci.auc(ro, method = "delong", conf.level = 0.95))
  data.frame(
    bm_p = abs(P$p - unname(bm$estimate)),
    bm_df = abs(vv[["df"]] - unname(bm$parameter)),
    bm_ci = max(abs(ci_mine - ci_bm)),
    np_p = abs(P$p - (1 - np$Estimator)),
    np_logit_ci_B = max(abs(ci_B - ci_np)),
    dl_p = abs(P$p - as.numeric(auc(ro))),
    dl_ci = max(abs((P$p + c(-1, 1) * qnorm(0.975) * se) - ci_dl[c(1, 3)]))
  )
})
tab <- do.call(rbind, rows)
print(signif(tab, 3))
cat("maximum absolute differences (nparcomp output is rounded to 3 digits):\n")
print(signif(sapply(tab, max), 3))

# Newcombe method 5 has no CRAN implementation. Check the score equation at the
# bounds and, for n1 = n2 = m, the Hanley and McNeil (1982) variance.
for (cs in cases[1:3]) {
  P <- rb2_parts(cs$x, cs$y)
  ci <- (rb2_ci_D(P, 0.95) + 1) / 2
  z2 <- qnorm(0.975)^2
  cat("Newcombe score residuals:", signif((P$p - ci)^2 - z2 * newcombe_var(ci, P$n1, P$n2), 3), "\n")
}
m <- 20
th <- 0.7
q1 <- th / (2 - th)
q2 <- 2 * th^2 / (1 + th)
hm <- (th * (1 - th) + (m - 1) * (q1 - th^2) + (m - 1) * (q2 - th^2)) / m^2
cat("Hanley-McNeil vs newcombe_var (n1 = n2):", hm, newcombe_var(th, m, m), "\n")

# One sample: Hajek variance vs the jackknife variance of the U-statistic
# (i != j), as ratios of variances of r_U = 2 theta_U - 1.
u_stat <- function(d) {
  s <- sign(outer(d, d, "+"))
  diag(s) <- NA
  mean(s, na.rm = TRUE)
}
for (n in c(10, 25, 50)) {
  rat <- sapply(1:200, function(i) {
    d <- rnorm(n, 0.4)
    jk <- vapply(seq_len(n), function(k) u_stat(d[-k]), 0)
    v_jack <- (n - 1) / n * sum((jk - mean(jk))^2)
    16 * var(rb1_parts(d)$h) / n / v_jack
  })
  cat("n =", n, " Hajek / jackknife variance (mean, range):", signif(mean(rat, na.rm = TRUE), 4), signif(range(rat, na.rm = TRUE), 4), " ((n-2)/(n-1))^2 =", signif(((n - 2) / (n - 1))^2, 4), "\n")
}
