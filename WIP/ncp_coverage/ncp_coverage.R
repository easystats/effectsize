# Coverage study for the noncentrality (ncp) CIs of Kendall's W and of rank
# epsilon / eta squared (effectsize#493, #494) against the percentile bootstrap.
#
# Re-run from the package root:
#   Rscript WIP/ncp_coverage/ncp_coverage.R
# Environment variables: NCP_REPS (default 2000), BOOT_REPS (default 500, the
# first BOOT_REPS samples of each condition), CORES (default all - 1),
# SEED (default 20261210), RLIB (optional extra library path),
# ONLY (optional "W" or "KW" to run one family).
# Output: ncp_coverage_summary.csv next to this script.
#
# Estimands (computed without the simulated samples):
#   W_inf = 12 sum_i (E[Rbar_i] - (n + 1) / 2)^2 / (n^3 - n - E[T]),
#     exact (pnorm) for normal errors, Monte Carlo with 1e6 blocks for t(3)
#     errors and for rounded (tied) normal errors. T is the tie term per block.
#   eps2_inf = 12 sum_i p_i (theta_i - 1/2)^2, exact (pnorm) for normal and
#     lognormal groups.
# The bootstrap here resamples blocks (W) or observations within groups (KW)
# like the package, but computes the statistic from precomputed ranks and uses
# type-6 quantiles, which equal boot::boot.ci(type = "perc") up to
# interpolation. This keeps the study within the time budget.

args <- commandArgs(FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- normalizePath(file.path(dirname(script), "..", ".."), winslash = "/")
if (nzchar(Sys.getenv("RLIB"))) .libPaths(c(Sys.getenv("RLIB"), .libPaths()))
env_int <- function(x, d) {
  v <- Sys.getenv(x)
  if (nzchar(v)) as.integer(v) else d
}
NCP_REPS <- env_int("NCP_REPS", 2000L)
BOOT_REPS <- min(env_int("BOOT_REPS", 500L), NCP_REPS)
CORES <- env_int("CORES", max(1L, parallel::detectCores() - 1L))
SEED <- env_int("SEED", 20261210L)
ONLY <- Sys.getenv("ONLY")
MC_B <- 1e6
ITER <- 200L
# .adjust_ci(0.95, "greater") = 0.9 (one-sided 95 %), two-sided 0.95
ALPHA_LEVELS <- c(one = 0.9, two = 0.95)

# Fast ncp solver ---------------------------------------------------------

# Same pivot as the package's .get_ncp_F() / .get_ncp_chi() (which use optim()
# and take 20 to 60 ms per call), solved with uniroot(). Equality with the
# package functions is checked at the start of the script.
ncp_bounds <- function(pfun, x, level) {
  a <- 1 - level
  if (!is.finite(x)) {
    return(c(NA_real_, NA_real_))
  }
  solve_ncp <- function(p) {
    if (pfun(x, 0) <= p) {
      return(0)
    }
    hi <- max(50, 4 * x)
    while (pfun(x, hi) > p) hi <- hi * 2
    stats::uniroot(function(l) pfun(x, l) - p, c(0, hi), tol = 1e-8)$root
  }
  c(solve_ncp(1 - a / 2), solve_ncp(a / 2))
}
ncp_F <- function(f, df1, df2, level) {
  ncp_bounds(function(x, l) stats::pf(x, df1, df2, ncp = l), f, level)
}
ncp_chi <- function(h, df, level) {
  ncp_bounds(function(x, l) stats::pchisq(x, df, ncp = l), h, level)
}

# Truth -------------------------------------------------------------------

w_inf_exact <- function(mu) {
  n <- length(mu)
  P <- stats::pnorm(outer(mu, mu, "-") / sqrt(2)) # P(X_i > X_k)
  diag(P) <- 0
  ER <- 1 + rowSums(P)
  12 * sum((ER - (n + 1) / 2)^2) / (n * (n^2 - 1))
}

w_inf_mc <- function(mu, E, round_x) {
  n <- length(mu)
  X <- E + rep(mu, each = nrow(E))
  if (round_x) X <- round(X)
  Rbar <- numeric(n)
  Tt <- numeric(nrow(X))
  for (i in seq_len(n)) {
    lt <- rowSums(X < X[, i])
    eq <- rowSums(X == X[, i])
    Rbar[i] <- mean(lt + (eq + 1) / 2)
    Tt <- Tt + (eq^2 - 1)
  }
  12 * sum((Rbar - (n + 1) / 2)^2) / (n^3 - n - mean(Tt))
}

solve_delta <- function(fun, target) {
  if (target == 0) {
    return(0)
  }
  stats::uniroot(function(d) fun(d) - target, c(0, 60), tol = 1e-6)$root
}

w_condition_truth <- function(n, error, target, seed) {
  set.seed(seed)
  base <- 0:(n - 1)
  if (error == "normal") {
    fun <- function(d) w_inf_exact(d * base)
  } else {
    E <- if (error == "t3") {
      matrix(stats::rt(MC_B * n, 3), MC_B, n)
    } else {
      matrix(stats::rnorm(MC_B * n), MC_B, n)
    }
    fun <- function(d) w_inf_mc(d * base, E, round_x = error == "tied")
  }
  delta <- solve_delta(fun, target)
  c(delta = delta, truth = fun(delta))
}

kw_condition_truth <- function(k, dist, target) {
  s <- if (dist == "lognormal") seq(1, 1.5, length.out = k) else rep(1, k)
  fun <- function(d) {
    mu <- d * (0:(k - 1))
    theta <- vapply(
      seq_len(k),
      function(i) mean(stats::pnorm((mu[i] - mu) / sqrt(s[i]^2 + s^2))),
      numeric(1)
    )
    12 * sum((theta - 1 / 2)^2) / k
  }
  delta <- solve_delta(fun, target)
  c(delta = delta, truth = fun(delta))
}

# Kendall's W -------------------------------------------------------------

# bootstrap quantiles: 5 % (one-sided 95 %), 2.5 % and 97.5 % (two-sided)
w_boot <- function(x, iter) {
  m <- nrow(x)
  n <- ncol(x)
  rk <- t(apply(x, 1, rank))
  Tb <- apply(rk, 1, function(r) {
    tt <- table(r)
    sum(tt^3 - tt)
  })
  idx <- matrix(sample.int(m, m * iter, replace = TRUE), m, iter)
  w <- vapply(
    seq_len(iter),
    function(b) {
      R <- colSums(rk[idx[, b], , drop = FALSE])
      (12 * sum(R^2) - 3 * m^2 * n * (n + 1)^2) /
        (m^2 * (n^3 - n) - m * sum(Tb[idx[, b]]))
    },
    numeric(1)
  )
  w <- w[is.finite(w)]
  stats::quantile(w, c(0.05, 0.025, 0.975), type = 6, names = FALSE)
}

w_rep <- function(n, m, delta, error, do_boot) {
  mu <- delta * (0:(n - 1))
  e <- if (error == "t3") stats::rt(m * n, 3) else stats::rnorm(m * n)
  x <- matrix(e, m, n) + rep(mu, each = m)
  if (error == "tied") x <- round(x)
  W <- .kendalls_w(x, verbose = FALSE)
  res <- list()
  if (is.finite(W)) {
    for (v in c("iman-davenport", "kendall")) {
      for (lv in names(ALPHA_LEVELS)) {
        df1 <- if (v == "kendall") n - 1 - 2 / m else n - 1
        df2 <- (m - 1) * df1
        lam <- if (W >= 1) {
          c(Inf, Inf)
        } else {
          ncp_F((m - 1) * W / (1 - W), df1, df2, ALPHA_LEVELS[[lv]])
        }
        for (mp in c("eta2", "N", "nm")) {
          b <- switch(
            mp,
            eta2 = lam / (lam + df2),
            N = lam / (lam + df1 + df2 + 1),
            nm = lam / (lam + n * m)
          )
          res[[paste("W", "ncp", paste(v, mp, sep = "|"), lv, sep = "|")]] <- b
        }
      }
    }
    if (do_boot) {
      q <- w_boot(x, ITER)
      res[["W|bootstrap|-|one"]] <- c(max(0, q[1]), 1)
      res[["W|bootstrap|-|two"]] <- pmin(1, pmax(0, q[2:3]))
    }
  }
  res
}

# Kruskal-Wallis ----------------------------------------------------------

kw_stat <- function(x, g, ng) {
  n <- length(x)
  Rg <- tapply(rank(x), g, sum)
  tt <- table(x)
  (12 / (n * (n + 1)) * sum(Rg^2 / ng) - 3 * (n + 1)) /
    (1 - sum(tt^3 - tt) / (n^3 - n))
}

kw_boot <- function(x, g, ng, k, iter) {
  n <- length(x)
  grp <- split(seq_len(n), g)
  Hs <- vapply(
    seq_len(iter),
    function(b) {
      xb <- x
      for (i in seq_len(k)) {
        xb[grp[[i]]] <- sample(x[grp[[i]]], ng[i], replace = TRUE)
      }
      kw_stat(xb, g, ng)
    },
    numeric(1)
  )
  Hs <- Hs[is.finite(Hs)]
  p <- c(0.05, 0.025, 0.975)
  list(
    epsilon = stats::quantile(Hs / (n - 1), p, type = 6, names = FALSE),
    eta = stats::quantile(pmax(0, (Hs - k + 1) / (n - k)), p, type = 6, names = FALSE)
  )
}

kw_rep <- function(k, ng_each, delta, dist, do_boot) {
  s <- if (dist == "lognormal") seq(1, 1.5, length.out = k) else rep(1, k)
  g <- factor(rep(seq_len(k), each = ng_each))
  ng <- rep(ng_each, k)
  z <- rep(delta * (0:(k - 1)), each = ng_each) +
    rep(s, each = ng_each) * stats::rnorm(k * ng_each)
  x <- if (dist == "lognormal") exp(z) else z
  n <- length(x)
  H <- kw_stat(x, g, ng)
  res <- list()
  for (lv in names(ALPHA_LEVELS)) {
    lam <- ncp_chi(H, k - 1, ALPHA_LEVELS[[lv]])
    res[[paste("epsilon", "ncp", "n-1", lv, sep = "|")]] <- lam / (n - 1)
    res[[paste("epsilon", "ncp", "n", lv, sep = "|")]] <- lam / n
    res[[paste("epsilon", "ncp", "df+n-1", lv, sep = "|")]] <- (lam + k - 1) / (n - 1)
    res[[paste("eta", "ncp", "n-k", lv, sep = "|")]] <- lam / (n - k)
    res[[paste("eta", "ncp", "n-1", lv, sep = "|")]] <- lam / (n - 1)
    res[[paste("eta", "ncp", "n", lv, sep = "|")]] <- lam / n
  }
  if (do_boot) {
    q <- kw_boot(x, g, ng, k, ITER)
    for (es in c("epsilon", "eta")) {
      res[[paste(es, "bootstrap", "-", "one", sep = "|")]] <- c(max(0, q[[es]][1]), 1)
      res[[paste(es, "bootstrap", "-", "two", sep = "|")]] <- pmin(1, pmax(0, q[[es]][2:3]))
    }
  }
  res
}

# Condition runner --------------------------------------------------------

summarise_reps <- function(reps, truth) {
  nms <- unique(unlist(lapply(reps, names)))
  rows <- lapply(nms, function(nm) {
    b <- do.call(rbind, lapply(reps, function(r) {
      if (is.null(r[[nm]])) {
        c(NA_real_, NA_real_)
      } else {
        pmin(1, pmax(0, r[[nm]]))
      }
    }))
    b <- b[stats::complete.cases(b), , drop = FALSE]
    one <- grepl("|one", nm, fixed = TRUE)
    below <- b[, 1] <= truth + 1e-12
    cover <- if (one) below else below & b[, 2] >= truth - 1e-12
    p <- mean(cover)
    data.frame(
      key = nm,
      reps = nrow(b),
      coverage = p,
      mcse = sqrt(p * (1 - p) / nrow(b)),
      width = mean(if (one) 1 - b[, 1] else b[, 2] - b[, 1]),
      lower_is_zero = mean(b[, 1] <= 1e-12),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

condition_truth <- function(cond, seed) {
  if (cond$family == "W") {
    w_condition_truth(cond$n, cond$error, cond$target, seed)
  } else {
    kw_condition_truth(cond$k, cond$error, cond$target)
  }
}

run_condition <- function(cond, tr, seed) {
  set.seed(seed)
  if (cond$family == "W") {
    reps <- lapply(seq_len(NCP_REPS), function(i) {
      w_rep(cond$n, cond$m, tr[["delta"]], cond$error, i <= BOOT_REPS)
    })
  } else {
    reps <- lapply(seq_len(NCP_REPS), function(i) {
      kw_rep(cond$k, cond$ng, tr[["delta"]], cond$error, i <= BOOT_REPS)
    })
  }
  s <- summarise_reps(reps, tr[["truth"]])
  s$delta <- tr[["delta"]]
  s$truth <- tr[["truth"]]
  cbind(cond[rep(1, nrow(s)), ], s, row.names = NULL)
}

# Main --------------------------------------------------------------------

conds_w <- expand.grid(
  family = "W", error = c("normal", "t3", "tied"), n = c(3, 5, 10),
  m = c(5, 10, 30), target = c(0, 0.1, 0.3, 0.6),
  k = NA, ng = NA, stringsAsFactors = FALSE
)
conds_kw <- expand.grid(
  family = "KW", error = c("normal", "lognormal"), k = c(2, 3, 5),
  ng = c(5, 10, 30), target = c(0, 0.05, 0.15, 0.3),
  n = NA, m = NA, stringsAsFactors = FALSE
)
conds <- rbind(conds_w, conds_kw[names(conds_w)])
if (nzchar(ONLY)) conds <- conds[conds$family == ONLY, ]
cond_list <- split(conds, seq_len(nrow(conds)))

# check the fast solver against the package functions
suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE))
set.seed(SEED)
for (i in 1:15) {
  f <- stats::rexp(1, 0.3)
  h <- stats::rexp(1, 0.2)
  for (lv in ALPHA_LEVELS) {
    stopifnot(
      isTRUE(all.equal(ncp_F(f, 4, 36, lv), .get_ncp_F(f, 4, 36, lv), tolerance = 0.01)),
      isTRUE(all.equal(ncp_chi(h, 2, lv), .get_ncp_chi(h, 2, lv), tolerance = 0.01))
    )
  }
}

cl <- parallel::makeCluster(CORES)
on.exit(parallel::stopCluster(cl))
invisible(parallel::clusterCall(cl, function(rlib, root) {
  if (nzchar(rlib)) .libPaths(c(rlib, .libPaths()))
  suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE))
  NULL
}, Sys.getenv("RLIB"), root))
parallel::clusterExport(cl, c(
  "NCP_REPS", "BOOT_REPS", "MC_B", "ITER", "ALPHA_LEVELS",
  "ncp_bounds", "ncp_F", "ncp_chi", "w_inf_exact", "w_inf_mc", "solve_delta", "w_condition_truth",
  "kw_condition_truth", "w_boot", "w_rep", "kw_stat", "kw_boot", "kw_rep",
  "summarise_reps", "condition_truth", "run_condition"
))
t0 <- Sys.time()
# truths depend on (family, error, n, k, target) only: compute them once
tkey <- paste(conds$family, conds$error, conds$n, conds$k, conds$target)
ukey <- which(!duplicated(tkey))
truths <- parallel::parLapplyLB(
  cl, ukey,
  function(i, cond_list, seed) condition_truth(cond_list[[i]], seed + i),
  cond_list = cond_list, seed = SEED + 1e5
)
names(truths) <- tkey[ukey]
cat("Truths done in", format(Sys.time() - t0), "
")
res <- parallel::parLapplyLB(
  cl, seq_along(cond_list),
  function(i, cond_list, truths, tkey, seed) {
    run_condition(cond_list[[i]], truths[[tkey[i]]], seed + i)
  },
  cond_list = cond_list, truths = truths, tkey = tkey, seed = SEED
)
out <- do.call(rbind, res)
parts <- strsplit(out$key, "|", fixed = TRUE)
out$es <- vapply(parts, `[`, "", 1)
out$method <- vapply(parts, `[`, "", 2)
out$variant <- vapply(parts, function(p) paste(p[-c(1, 2, length(p))], collapse = "|"), "")
out$interval <- vapply(parts, function(p) p[length(p)], "")
out$key <- NULL
csv <- file.path(dirname(script), "ncp_coverage_summary.csv")
if (nzchar(ONLY) && file.exists(csv)) {
  # keep the rows of the family that was not re-run
  old <- utils::read.csv(csv, stringsAsFactors = FALSE)
  out <- rbind(old[old$family != ONLY, names(out)], out)
}
utils::write.csv(out, csv, row.names = FALSE)
cat("Done in", format(Sys.time() - t0), "\n")
