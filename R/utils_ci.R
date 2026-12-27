# NCP -------------------------

#' @keywords internal
.get_ncp_F <- function(f, df, df_error, conf.level = 0.9) {
  if (!is.finite(f) || !is.finite(df) || !is.finite(df_error)) {
    return(c(NA, NA))
  }

  alpha <- 1 - conf.level
  probs <- c(alpha / 2, 1 - alpha / 2)

  lambda <- f * df
  init <- rep(ifelse(lambda < 2, 2, lambda / 2), 2)
  ncp <- suppressWarnings(stats::optim(
    par = init,
    fn = function(x) {
      quan <- stats::qf(p = probs, df, df_error, ncp = x)
      sum(abs(quan - f))
    },
    control = list(abstol = 1e-09)
  ))
  f_ncp <- sort(ncp$par)

  if (f <= stats::qf(probs[1], df, df_error)) {
    f_ncp[2] <- 0
  }

  if (f <= stats::qf(probs[2], df, df_error)) {
    f_ncp[1] <- 0
  }

  .polish_ncp(
    function(x, ncp) stats::pf(x, df, df_error, ncp = ncp),
    f,
    f_ncp,
    probs
  )
}


#' @keywords internal
.get_ncp_t <- function(t, df_error, conf.level = 0.95) {
  if (!is.finite(t) || !is.finite(df_error)) {
    return(c(NA, NA))
  }

  alpha <- 1 - conf.level
  probs <- c(alpha / 2, 1 - alpha / 2)
  init <- rep(ifelse(abs(t) < 2, sign(t) * 2, t / 2), 2)
  ncp <- suppressWarnings(stats::optim(
    par = init,
    fn = function(x) {
      quan <- stats::qt(p = probs, df = df_error, ncp = x)
      sum(abs(quan - t))
    },
    control = list(abstol = 1e-09)
  ))

  unname(sort(ncp$par))
}

#' @keywords internals
.get_ncp_chi <- function(chisq, df, conf.level = 0.95) {
  if (!is.finite(chisq) || !is.finite(df)) {
    return(c(NA, NA))
  }

  alpha <- 1 - conf.level
  probs <- c(alpha / 2, 1 - alpha / 2)
  init <- rep(ifelse(chisq < 2, 2, chisq / 2), 2)
  ncp <- suppressWarnings(stats::optim(
    par = init,
    fn = function(x) {
      quan <- stats::qchisq(p = probs, df, ncp = x)
      sum(abs(quan - chisq))
    },
    control = list(abstol = 1e-09)
  ))
  chi_ncp <- sort(ncp$par)

  if (chisq <= stats::qchisq(probs[1], df)) {
    chi_ncp[2] <- 0
  }

  if (chisq <= stats::qchisq(probs[2], df)) {
    chi_ncp[1] <- 0
  }

  .polish_ncp(
    function(x, ncp) stats::pchisq(x, df, ncp = ncp),
    chisq,
    chi_ncp,
    probs
  )
}

# optim() can stop short of the root for one of the two bounds. Re-solve a
# bound with uniroot() when its tail probability is off by more than 1e-6.
#' @keywords internal
.polish_ncp <- function(pfun, x, ncp, probs) {
  targets <- rev(probs)
  for (i in 1:2) {
    # Skip if ncp = 0 or probability is off by less than 1e-6
    if (ncp[i] <= 0 || abs(pfun(x, ncp[i]) - targets[i]) < 1e-06) {
      next
    }

    # Define search interval:
    hi <- max(50, 4 * x, 2 * ncp[i])
    while (pfun(x, hi) > targets[i]) {
      hi <- hi * 2
    }

    # Find root:
    ncp[i] <- stats::uniroot(
      function(l) pfun(x, l) - targets[i],
      c(0, hi),
      tol = 1e-09
    )$root
  }
  ncp
}

# Validators --------------------------------------

#' @keywords internal
.test_ci <- function(ci) {
  if (is.null(ci)) {
    return(FALSE)
  }
  if (
    !is.numeric(ci) ||
      length(ci) != 1L ||
      ci < 0 ||
      ci > 1
  ) {
    insight::format_error("ci must be a single numeric value between (0, 1)")
  }
  TRUE
}

#' @keywords internal
.adjust_ci <- function(ci, alternative) {
  if (alternative == "two.sided") {
    return(ci)
  }

  2 * ci - 1
}

#' @keywords internal
.limit_ci <- function(out, alternative, lb, ub) {
  if (alternative == "two.sided") {
    return(out)
  }

  if (alternative == "less") {
    out$CI_low <- lb
  } else if (alternative == "greater") {
    out$CI_high <- ub
  }

  out
}

#' @keywords internal
.fix_ci_lb <- function(out, ci, p_val, alternative) {
  # Only fix lower bound if we're estimating it (so alternative is "greater" or "two.sided")
  if (alternative == "less") {
    return(out)
  }

  lb_is_zero <- out$CI_low == 0
  ub_is_zero <- out$CI_high == 0

  switch(
    alternative,
    "greater" = {
      is_sig <- p_val < (1 - ci)
    },
    "two.sided" = {
      is_sig <- p_val < (1 - ci) / 2
    }
  )

  miss <- !stats::complete.cases(lb_is_zero, ub_is_zero, is_sig)

  # Make lower bound 0 if not significant
  set_to_0 <- !miss & !is_sig & !lb_is_zero
  if (any(set_to_0)) {
    out$CI_low[set_to_0] <- 0
  }

  # Make lower bound a small value if significant (only if ub is not 0)
  set_to_small <- !miss & is_sig & lb_is_zero & !ub_is_zero
  if (any(set_to_small)) {
    i <- which(is_effectsize_name(colnames(out)))
    out$CI_low[set_to_small] <- out[set_to_small, i] * 0.1
  }

  out
}


#' @keywords internal
.boot_percentile_ci <- function(R, ci.level) {
  # boot::boot.ci() drops non-finite bootstrap estimates, but returns NULL
  # when the remaining estimates are all equal and errors when none remain.
  # The percentile CI of a constant is that value.
  estimates <- R$t[, 1]
  estimates <- estimates[is.finite(estimates)]
  if (length(estimates) == 0L) {
    insight::format_warning(
      "Bootstrap CIs could not be computed (all bootstrap estimates are `NA`)."
    )
    return(c(NA_real_, NA_real_))
  }
  if (diff(range(estimates)) <= 1e-08) {
    return(rep(mean(estimates), 2))
  }
  bCI <- boot::boot.ci(R, conf = ci.level, type = "perc")$percent
  utils::tail(as.vector(bCI), 2)
}

#' @keywords internal
.match.alt <- function(alternative, two.sided = TRUE) {
  if (is.null(alternative)) {
    if (two.sided) {
      return("two.sided")
    } else {
      return("greater")
    }
  }

  match.arg(alternative, c("two.sided", "less", "greater"))
}
