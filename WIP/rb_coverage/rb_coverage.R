# Coverage study for rank-biserial CIs (effectsize#500).
#
# Re-run from the package root:
#   Rscript WIP/rb_coverage/rb_coverage.R
# Environment variables: REPS (default 4000), CORES (default 20), SEED
# (default 20261212), ONLY ("two" or "paired"), CHECK_TRUTH=1 (compare the true
# values with Monte Carlo values from 1e6 draws, then exit).
# Output: rb_coverage_summary.csv (per condition and method) and
# rb_coverage_by_method.csv (aggregated) next to this script.
#
# Estimands
# - Two samples: r = 2p - 1, p = P(X > Y) + 0.5 P(X = Y). X is the first sample.
# - Paired / one sample: D = x - y - mu with zeros dropped (as rank_biserial()
#   does). r = 2 theta - 1, theta = P(D_i + D_j > 0) + 0.5 P(D_i + D_j = 0),
#   i != j, for D conditional on D != 0. The package estimator includes the
#   i = j Walsh averages and is biased at small n (column `bias`).
# True values: closed form (normal), numerical integration (t3, lognormal,
# skewed) or exact probabilities (ordinal); CHECK_TRUTH=1 compares them to
# Monte Carlo.
# Levels: two-sided 95 % and the one-sided 95 % bounds, which equal the bounds
# of the two-sided 90 % interval (`.adjust_ci()` uses 2 * ci - 1).

args0 <- commandArgs(FALSE)
here <- dirname(sub("^--file=", "", args0[grep("^--file=", args0)]))
if (length(here) == 0L || here == "") here <- "WIP/rb_coverage"
source(file.path(here, "rb_ci_candidates.R"))

REPS <- as.integer(Sys.getenv("REPS", "4000"))
CORES <- as.integer(Sys.getenv("CORES", "20"))
SEED <- as.integer(Sys.getenv("SEED", "20261212"))
ONLY <- Sys.getenv("ONLY", "")
P_TARGETS <- c(0.5, 0.6, 0.7, 0.8, 0.9, 0.95)
CUTS <- c(-1.5, -0.5, 0.5, 1.5)
CONFS <- c(0.95, 0.9)

# True values ----------------------------------------------------------

# Two samples: P(X > Y) for shift delta.
p_two <- function(dist, delta) {
  switch(
    dist,
    normal = stats::pnorm(delta / sqrt(2)),
    normal_sd3 = stats::pnorm(delta / sqrt(10)),
    normal_sd3r = stats::pnorm(delta / sqrt(10)),
    lognormal = stats::integrate(
      function(a) stats::dlnorm(a) * stats::plnorm(a + delta),
      0,
      Inf,
      rel.tol = 1e-10
    )$value,
    t3 = stats::integrate(
      function(a) stats::dt(a, 3) * stats::pt(a + delta, 3),
      -Inf,
      Inf,
      rel.tol = 1e-10
    )$value,
    ordinal = {
      px <- diff(c(0, stats::pnorm(CUTS - delta), 1))
      py <- diff(c(0, stats::pnorm(CUTS), 1))
      sum(px * (cumsum(py) - py + 0.5 * py))
    }
  )
}

# Paired: theta for D = mu + e (D conditional on D != 0 for ordinal).
theta_pair <- function(dist, mu) {
  switch(
    dist,
    normal = stats::pnorm(sqrt(2) * mu),
    t3 = stats::integrate(
      function(a) stats::dt(a, 3) * stats::pt(a + 2 * mu, 3),
      -Inf,
      Inf,
      rel.tol = 1e-10
    )$value,
    skewed = {
      # D = mu + L - exp(1/2), L lognormal; P(L_i + L_j > cc)
      cc <- 2 * (exp(0.5) - mu)
      stats::integrate(
        function(a) {
          stats::dlnorm(a) * ifelse(cc - a <= 0, 1, 1 - stats::plnorm(pmax(cc - a, 0)))
        },
        0,
        Inf,
        rel.tol = 1e-10,
        subdivisions = 1000L
      )$value
    },
    ordinal = {
      pm <- diff(c(0, stats::pnorm(CUTS - mu), 1))
      vals <- -2:2
      keep <- vals != 0
      pm <- pm[keep] / sum(pm[keep])
      vals <- vals[keep]
      s <- outer(vals, vals, "+")
      w <- outer(pm, pm)
      sum(w[s > 0]) + 0.5 * sum(w[s == 0])
    }
  )
}

solve_two <- function(dist, p) {
  if (p == 0.5) {
    return(0)
  }
  stats::uniroot(function(d) p_two(dist, d) - p, c(0, 60), tol = 1e-12)$root
}
solve_pair <- function(dist, th) {
  if (dist %in% c("normal", "t3", "ordinal") && th == 0.5) {
    return(0)
  }
  stats::uniroot(function(m) theta_pair(dist, m) - th, c(-5, 60), tol = 1e-12)$root
}

# Sampling -------------------------------------------------------------

rdisc <- function(n, mu) {
  as.integer(cut(stats::rnorm(n, mu), c(-Inf, CUTS, Inf))) - 1L
}

gen_two <- function(dist, n1, n2, delta) {
  switch(
    dist,
    normal = list(x = stats::rnorm(n1, delta), y = stats::rnorm(n2)),
    normal_sd3 = list(x = stats::rnorm(n1, delta, 3), y = stats::rnorm(n2)),
    normal_sd3r = list(x = stats::rnorm(n1, delta), y = stats::rnorm(n2, 0, 3)),
    lognormal = list(x = delta + stats::rlnorm(n1), y = stats::rlnorm(n2)),
    t3 = list(x = delta + stats::rt(n1, 3), y = stats::rt(n2, 3)),
    ordinal = list(x = rdisc(n1, delta), y = rdisc(n2, 0))
  )
}

gen_pair <- function(dist, n, mu) {
  switch(
    dist,
    normal = stats::rnorm(n, mu),
    t3 = mu + stats::rt(n, 3),
    skewed = mu + stats::rlnorm(n) - exp(0.5),
    ordinal = rdisc(n, mu) - 2L
  )
}

# One condition --------------------------------------------------------

.safe <- function(expr) {
  out <- suppressWarnings(tryCatch(expr, error = function(e) c(NA_real_, NA_real_)))
  pmin(1, pmax(-1, out))
}

run_condition <- function(cond, reps, seed) {
  set.seed(seed)
  two <- cond$design == "two"
  meths <- if (two) c("A", "B", "C", "D") else c("A", "B", "C", "D")
  truth <- 2 * cond$target - 1
  delta <- if (two) solve_two(cond$dist, cond$target) else solve_pair(cond$dist, cond$target)
  res <- array(
    NA_real_,
    c(reps, length(meths), 2, 2),
    dimnames = list(NULL, meths, c("95", "90"), c("lo", "hi"))
  )
  est <- rep(NA_real_, reps)
  sep <- logical(reps)
  for (i in seq_len(reps)) {
    if (two) {
      s <- gen_two(cond$dist, cond$n1, cond$n2, delta)
      P <- rb2_parts(s$x, s$y)
      est[i] <- 2 * P$p - 1
      vv <- rb2_bm_var(P)
      sep[i] <- !(vv[["a"]] + vv[["b"]] > 0)
      for (k in 1:2) {
        res[i, "A", k, ] <- .safe(rb2_ci_A(P, CONFS[k]))
        res[i, "B", k, ] <- .safe(rb2_ci_BC(P, CONFS[k], FALSE))
        res[i, "C", k, ] <- .safe(rb2_ci_BC(P, CONFS[k], TRUE))
        res[i, "D", k, ] <- .safe(rb2_ci_D(P, CONFS[k]))
      }
    } else {
      P <- rb1_parts(gen_pair(cond$dist, cond$n1, delta))
      if (is.null(P)) {
        next
      }
      est[i] <- P$r
      sep[i] <- !(P$n > 1 && stats::var(P$h) > 0)
      for (k in 1:2) {
        res[i, "A", k, ] <- .safe(rb1_ci_A(P, CONFS[k]))
        res[i, "B", k, ] <- .safe(rb1_ci_BC(P, CONFS[k], FALSE))
        res[i, "C", k, ] <- .safe(rb1_ci_BC(P, CONFS[k], TRUE))
        res[i, "D", k, ] <- .safe(rb1_ci_BC(P, CONFS[k], TRUE, jack = TRUE))
      }
    }
  }
  do.call(
    rbind,
    lapply(meths, function(m) {
      lo95 <- res[, m, "95", "lo"]
      hi95 <- res[, m, "95", "hi"]
      lo90 <- res[, m, "90", "lo"]
      hi90 <- res[, m, "90", "hi"]
      ok <- !is.na(lo95) & !is.na(hi95)
      mn <- function(x) mean(x, na.rm = TRUE)
      c2 <- (lo95 <= truth) & (hi95 >= truth)
      data.frame(
        cond,
        method = m,
        true_r = truth,
        reps = reps,
        cover2 = mn(c2),
        se2 = sqrt(mn(c2) * (1 - mn(c2)) / sum(ok)),
        miss_below = mn(lo95 > truth),
        miss_above = mn(hi95 < truth),
        width2 = mn(hi95 - lo95),
        cover_lower = mn(lo90 <= truth),
        cover_upper = mn(hi90 >= truth),
        width1 = mn(hi90 - lo90),
        degenerate = mn(hi95 - lo95 < 1e-8),
        na_rate = mean(!ok),
        sep_rate = mean(sep),
        mean_est = mean(est, na.rm = TRUE),
        bias = mean(est, na.rm = TRUE) - truth
      )
    })
  )
}

# Conditions -----------------------------------------------------------

make_conditions <- function() {
  two <- expand.grid(
    design = "two",
    size = c("5-5", "10-10", "20-20", "50-50", "10-30"),
    dist = c("normal", "normal_sd3", "normal_sd3r", "lognormal", "t3", "ordinal"),
    target = P_TARGETS,
    stringsAsFactors = FALSE
  )
  two$n1 <- as.integer(sub("-.*", "", two$size))
  two$n2 <- as.integer(sub(".*-", "", two$size))
  pr <- expand.grid(
    design = "paired",
    size = as.character(c(5, 10, 20, 50)),
    dist = c("normal", "t3", "skewed", "ordinal"),
    target = P_TARGETS,
    stringsAsFactors = FALSE
  )
  pr$n1 <- as.integer(pr$size)
  pr$n2 <- NA_integer_
  rbind(two, pr)
}

if (nzchar(Sys.getenv("CHECK_TRUTH"))) {
  set.seed(1)
  M <- 1e6
  out <- list()
  for (dist in c("normal", "normal_sd3", "lognormal", "t3", "ordinal")) {
    d <- solve_two(dist, 0.8)
    s <- gen_two(dist, M, M, d)
    R <- rank(c(s$x, s$y))
    pm <- (sum(R[seq_len(M)]) - M * (M + 1) / 2) / M^2
    out[[dist]] <- data.frame(design = "two", dist, exact = p_two(dist, d), mc = pm)
  }
  for (dist in c("normal", "t3", "skewed", "ordinal")) {
    m <- solve_pair(dist, 0.8)
    d1 <- gen_pair(dist, M, m)
    d2 <- gen_pair(dist, M, m)
    if (dist == "ordinal") {
      ok <- d1 != 0 & d2 != 0
      d1 <- d1[ok]
      d2 <- d2[ok]
    }
    s <- d1 + d2
    out[[paste0("p", dist)]] <- data.frame(
      design = "paired",
      dist,
      exact = theta_pair(dist, m),
      mc = mean((s > 0) + 0.5 * (s == 0))
    )
  }
  print(do.call(rbind, out), row.names = FALSE)
  quit(save = "no")
}

conds <- make_conditions()
if (nzchar(ONLY)) {
  conds <- conds[conds$design == ONLY, ]
}
conds$id <- seq_len(nrow(conds))
cat("conditions:", nrow(conds), " reps:", REPS, " cores:", CORES, "\n")

cl <- parallel::makeCluster(min(CORES, nrow(conds)))
parallel::clusterExport(cl, setdiff(ls(globalenv(), all.names = TRUE), "cl"), envir = globalenv())
t0 <- Sys.time()
res <- parallel::parLapplyLB(cl, seq_len(nrow(conds)), function(i) {
  cd <- conds[i, ]
  run_condition(cd, REPS, SEED + cd$id)
})
parallel::stopCluster(cl)
res <- do.call(rbind, res)
cat("elapsed (min):", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "\n")
res <- res[order(res$id, res$method), ]
res[sapply(res, is.numeric)] <- lapply(res[sapply(res, is.numeric)], signif, 5)
utils::write.csv(res, file.path(here, "rb_coverage_summary.csv"), row.names = FALSE)

# Aggregate ------------------------------------------------------------
res$nmin <- pmin(res$n1, ifelse(is.na(res$n2), res$n1, res$n2))
res$big <- ifelse(res$nmin >= 10, "n>=10", "n<10")
nom <- function(cv, reps) cv < 0.95 - 2 * sqrt(0.95 * 0.05 / reps)
ag <- function(d) {
  data.frame(
    min_cover2 = min(d$cover2),
    mean_cover2 = mean(d$cover2),
    min_lower = min(d$cover_lower),
    min_upper = min(d$cover_upper),
    mean_lower = mean(d$cover_lower),
    mean_upper = mean(d$cover_upper),
    mean_width2 = mean(d$width2),
    n_below2 = sum(nom(d$cover2, d$reps)),
    n_below_lower = sum(nom(d$cover_lower, d$reps)),
    n_below_upper = sum(nom(d$cover_upper, d$reps)),
    n_cond = nrow(d)
  )
}
keys <- unique(res[c("design", "big", "method")])
by_method <- do.call(
  rbind,
  lapply(seq_len(nrow(keys)), function(i) {
    d <- res[res$design == keys$design[i] & res$big == keys$big[i] & res$method == keys$method[i], ]
    cbind(keys[i, ], ag(d))
  })
)
by_method <- by_method[order(by_method$design, by_method$big, by_method$method), ]
by_method[sapply(by_method, is.numeric)] <- lapply(by_method[sapply(by_method, is.numeric)], signif, 4)
utils::write.csv(by_method, file.path(here, "rb_coverage_by_method.csv"), row.names = FALSE)
print(by_method, row.names = FALSE)
