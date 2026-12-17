#' Dominance Effect Sizes for Rank Based Differences
#'
#' Compute the rank-biserial correlation (\eqn{r_{rb}}{r_rb}) and Cliff's *delta*
#' (\eqn{\delta}) effect sizes for non-parametric
#' (rank sum) differences. These effect sizes of dominance are closely related
#' to the [Common Language Effect Sizes][cohens_u3]. Pair with any reported
#' [`stats::wilcox.test()`].
#'
#' @inheritParams p_superiority
#' @inheritParams cohens_d
#' @param x,y A numeric or ordered vector, or a character name of one in `data`.
#'   Any missing values (`NA`s) are dropped from the resulting vector. `x` can
#'   also be a formula (see [`stats::wilcox.test()`]), in which case `y` is
#'   ignored.
#' @param mu a number indicating the value around which (a-)symmetry (for
#'   one-sample or paired samples) or shift (for independent samples) is to be
#'   estimated. See [stats::wilcox.test].
#' @param zeros How to treat zero differences (`(x - y) - mu == 0`) in the one
#'   sample and paired samples cases. `"drop"` (default) discards them before
#'   ranking, as [stats::wilcox.test()] does (Wilcoxon, 1945). `"pratt"` keeps
#'   them in the ranking and then gives them no signed rank (Pratt, 1959). This
#'   lowers the magnitude of the effect size when zero differences occur.
#'
#' @details
#'
#' The rank-biserial correlation is appropriate for non-parametric tests of
#' differences - both for the one sample or paired samples case, that would
#' normally be tested with Wilcoxon's Signed Rank Test (giving the
#' **matched-pairs** rank-biserial correlation) and for two independent samples
#' case, that would normally be tested with Mann-Whitney's *U* Test (giving
#' **Glass'** rank-biserial correlation). See [stats::wilcox.test]. In both
#' cases, the correlation represents the difference between the proportion of
#' favorable and unfavorable pairs / signed ranks (Kerby, 2014). Values range
#' from `-1` complete dominance of the second sample (*all* values of the second
#' sample are larger than *all* the values of the first sample) to `+1` complete
#' dominance of the fist sample (*all* values of the second sample are smaller
#' than *all* the values of the first sample).
#' \cr\cr
#' Cliff's *delta* is an alias to the rank-biserial correlation in the two sample case.
#' \cr\cr
#' For the one sample and paired samples cases, zero differences are discarded
#' by default. With `zeros = "pratt"` they are retained in the ranking and
#' count toward the maximal rank sum (Pratt, 1959). See examples.
#'
#' # Ties
#' When tied values occur, they are each given the average of the ranks that
#' would have been given had no ties occurred. This results in an effect size of
#' reduced magnitude. A correction has been applied for Kendall's *W*.
#'
#' # Confidence (Compatibility) Intervals (CIs)
#' Confidence intervals are computed on Fisher's *z* scale, `atanh(r)`, and back-transformed with `tanh()`.
#'
#' **Two independent samples.** The estimand is \eqn{r = 2p - 1}, where \eqn{p
#' = P(X > Y) + 0.5 P(X = Y)} and `X` is the first sample. The variance of the
#' estimate \eqn{\hat{p}} is the Brunner-Munzel placement variance,
#' \eqn{\widehat{Var}(u)/n_1 + \widehat{Var}(v)/n_2}, where \eqn{u} and
#' \eqn{v} are the placement values of the two samples (Brunner & Munzel,
#' 2000; Neubert & Brunner, 2007). The interval uses the delta method for
#' Fisher's *z* and a *t* quantile with the Brunner-Munzel (Satterthwaite)
#' degrees of freedom. If the variance estimate is zero (complete separation
#' of the samples, or all values tied), the score interval of Newcombe (2006,
#' method 5) is returned.
#'
#' **One sample and paired samples.** The differences \eqn{D} used for the CI
#' are the differences used for the estimate: with `zeros = "drop"` the zero
#' differences are removed, and with `zeros = "pratt"` they are kept and count
#' in `n` (the signed rank sum with ranked zeros equals the signed count of all
#' Walsh averages, so zeros enter the U-statistic with their zero sign). The
#' estimand is \eqn{r = 2\theta - 1}, where \eqn{\theta = P(D_i + D_j > 0) +
#' 0.5 P(D_i + D_j = 0)}, \eqn{i \ne j}, for these differences.
#' The estimator sums over all Walsh averages, including \eqn{i = j}, and is
#' therefore slightly biased towards `2 P(D > 0) - 1` in small samples. The
#' variance is the jackknife variance of the U-statistic,
#' \eqn{4 \widehat{Var}(h) (n - 1)^2 / (n (n - 2)^2)}, where \eqn{h_i} is the
#' Hajek projection (the Hajek variance times \eqn{((n - 1) / (n - 2))^2};
#' Hoeffding, 1948; Lee, 1990). The interval uses a *t* quantile with `n - 1`
#' degrees of freedom. If the variance estimate is zero (or `n = 2`), a Wilson
#' score interval for \eqn{\theta} is returned.
#'
#' These intervals replace the previous normal-approximation intervals, whose
#' variance was computed under the null hypothesis and which undercovered
#' (effectsize#500). In a simulation study (`WIP/rb_coverage/` in the package
#' sources), the new intervals reach nominal coverage for most, but not all,
#' conditions. Coverage can remain below nominal for very small samples, strongly
#' unequal variances in unbalanced designs, and large effects with heavy tails or
#' skew.
#'
#' The Common Language Effect Sizes that are transformations of the rank-biserial
#' correlation (`p_superiority(parametric = FALSE)`, `vd_a()`, `wmw_odds()`, see
#' [rb_to_p_superiority()]) inherit these intervals. The non-parametric `cohens_u1()`,
#' `cohens_u2()`, `cohens_u3()` and `p_overlap()` use the bootstrap.
#'
#' @inheritSection effectsize_CIs CIs and Significance Tests
#' @inheritSection print.effectsize_table Plotting with `see`
#'
#' @return A data frame with the effect size `r_rank_biserial` and its CI
#'   (`CI_low` and `CI_high`).
#'
#' @family standardized differences
#' @family rank-based effect sizes
#'
#' @examples
#' \donttest{
#' data(mtcars)
#' mtcars$am <- factor(mtcars$am)
#' mtcars$cyl <- factor(mtcars$cyl)
#'
#' # Two Independent Samples ----------
#' (rb <- rank_biserial(mpg ~ am, data = mtcars))
#' # Same as:
#' # rank_biserial("mpg", "am", data = mtcars)
#' # rank_biserial(mtcars$mpg[mtcars$am=="0"], mtcars$mpg[mtcars$am=="1"])
#' # cliffs_delta(mpg ~ am, data = mtcars)
#'
#' # More options:
#' rank_biserial(mpg ~ am, data = mtcars, mu = -5)
#' print(rb, append_CLES = TRUE)
#'
#'
#' # One Sample ----------
#' # Adapted from help("wilcox.test")
#' x <- c(1.83, 0.50, 1.62, 2.48, 1.68, 1.88, 1.55, 1.30, 3.06)
#' y <- c(0.878, 0.647, 0.598, 2.05, 1.06, 1.29, 1.06, 1.29, 3.06) # last observation didn't change
#' depression <- data.frame(first = x, second = y, change = y - x)
#'
#' rank_biserial(change ~ 1, data = depression)
#'
#' # same as:
#' # rank_biserial("change", data = depression)
#' # rank_biserial(depression$change)
#'
#' # More options:
#' rank_biserial(change ~ 1, data = depression, mu = -0.5)
#' rank_biserial(change ~ 1, data = depression, zeros = "pratt") # keeps zeros
#'
#'
#' # Paired Samples ----------
#' (rb <- rank_biserial(Pair(first, second) ~ 1, data = depression))
#'
#' # same as:
#' # rank_biserial(depression$first, depression$second, paired = TRUE)
#'
#' interpret_rank_biserial(0.78)
#' interpret(rb, rules = "funder2019")
#' }
#'
#' @references
#' - Cureton, E. E. (1956). Rank-biserial correlation. Psychometrika, 21(3),
#' 287-290.
#'
#' - Glass, G. V. (1965). A ranking variable analogue of biserial correlation:
#' Implications for short-cut item analysis. Journal of Educational Measurement,
#' 2(1), 91-95.
#'
#' - Kerby, D. S. (2014). The simple difference formula: An approach to teaching
#' nonparametric correlation. Comprehensive Psychology, 3, 11-IT.
#'
#' - King, B. M., & Minium, E. W. (2008). Statistical reasoning in the
#' behavioral sciences. John Wiley & Sons Inc.
#'
#' - Cliff, N. (1993). Dominance statistics: Ordinal analyses to answer ordinal
#' questions. Psychological bulletin, 114(3), 494.
#'
#' - Brunner, E., & Munzel, U. (2000). The nonparametric Behrens-Fisher problem:
#' Asymptotic theory and a small-sample approximation. Biometrical Journal,
#' 42(1), 17-25.
#'
#' - Neubert, K., & Brunner, E. (2007). A studentized permutation test for the
#' non-parametric Behrens-Fisher problem. Computational Statistics & Data
#' Analysis, 51(10), 5192-5204.
#'
#' - Newcombe, R. G. (2006). Confidence intervals for an effect size measure
#' based on the Mann-Whitney statistic. Part 2: Asymptotic methods and
#' evaluation. Statistics in Medicine, 25(4), 559-573.
#'
#' - Hoeffding, W. (1948). A class of statistics with asymptotically normal
#' distribution. Annals of Mathematical Statistics, 19(3), 293-325.
#'
#' - Lee, A. J. (1990). U-statistics: Theory and practice. Marcel Dekker.
#' - Pratt, J. W. (1959). Remarks on zeros and ties in the Wilcoxon signed rank
#' procedures. Journal of the American Statistical Association, 54(287),
#' 655-667. \doi{10.1080/01621459.1959.10501526}
#'
#' - Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics
#' Bulletin, 1(6), 80-83.
#'
#' - Tomczak, M., & Tomczak, E. (2014). The need to report effect size estimates
#' revisited. An overview of some recommended measures of effect size.
#'
#'
#' @export
rank_biserial <- function(
  x,
  y = NULL,
  data = NULL,
  mu = 0,
  paired = FALSE,
  reference = NULL,
  ci = 0.95,
  alternative = "two.sided",
  verbose = TRUE,
  ...,
  zeros = c("drop", "pratt")
) {
  alternative <- .match.alt(alternative)
  zeros <- match.arg(zeros)

  if (.is_htest_of_type(x, "Wilcoxon", "Wilcoxon-test")) {
    return(effectsize(x, verbose = verbose, type = "rb"))
  }

  ## Prep data
  out <- .get_data_2_samples(
    x,
    y,
    data,
    paired = paired,
    reference = reference,
    allow_ordered = TRUE,
    verbose = verbose,
    ...
  )
  x <- out[["x"]]
  y <- out[["y"]]
  paired <- out[["paired"]]

  if (is.null(y)) {
    y <- 0
    is_paired_or_onesample <- TRUE
  } else {
    is_paired_or_onesample <- paired
  }

  ## Compute
  r_rbs <- .r_rbs(
    x,
    y,
    mu = mu,
    paired = is_paired_or_onesample,
    zeros = zeros,
    verbose = verbose
  )
  out <- data.frame(r_rank_biserial = as.vector(r_rbs))

  ## CI
  if (.test_ci(ci)) {
    out$CI <- ci
    ci.level <- .adjust_ci(ci, alternative)

    conf_int <- if (is_paired_or_onesample) {
      .rb_ci_paired((x - y) - mu, r_rbs, ci.level, zeros = zeros)
    } else {
      .rb_ci_two_samples(x - mu, y, r_rbs, ci.level)
    }
    out$CI_low <- conf_int[1]
    out$CI_high <- conf_int[2]
    ci_method <- list(method = "fisher_z", distribution = "t")
    out <- .limit_ci(out, alternative, -1, 1)
  } else {
    ci_method <- alternative <- NULL
  }

  class(out) <- c(
    "effectsize_difference",
    "effectsize_table",
    "see_effectsize_table",
    class(out)
  )
  attr(out, "paired") <- paired
  attr(out, "mu") <- mu
  attr(out, "ci") <- ci
  attr(out, "ci_method") <- ci_method
  attr(out, "approximate") <- FALSE
  attr(out, "alternative") <- alternative
  out
}

#' @export
#' @rdname rank_biserial
cliffs_delta <- function(
  x,
  y = NULL,
  data = NULL,
  mu = 0,
  reference = NULL,
  ci = 0.95,
  alternative = "two.sided",
  verbose = TRUE,
  ...
) {
  cl <- match.call()
  data <- .get_data_2_samples(
    x,
    y,
    data,
    verbose = verbose,
    allow_ordered = TRUE,
    reference = reference,
    ...
  )
  x <- data$x
  y <- data$y
  if (is.null(y) || isTRUE(cl$paired) || isTRUE(data[["paired"]])) {
    insight::format_error(
      "This effect size is only applicable for two independent samples."
    )
  }

  cl[[1]] <- quote(effectsize::rank_biserial)
  cl$x <- x
  cl$y <- y
  eval.parent(cl)
}


# Utils -------------------------------------------------------------------

#' @keywords internal
.r_rbs <- function(x, y, mu, paired, zeros = "drop", verbose = FALSE) {
  if (paired) {
    Ry <- .safe_ranktransform(
      (x - y) - mu,
      sign = TRUE,
      zero = c("pratt" = "signrank", "drop" = "na")[zeros],
      verbose = verbose
    )
    Ry <- stats::na.omit(Ry)
    n <- length(Ry)
    S <- (n * (n + 1) / 2)

    U1 <- sum(Ry[Ry > 0], na.rm = TRUE)
    U2 <- -sum(Ry[Ry < 0], na.rm = TRUE)
  } else {
    Ry <- .safe_ranktransform(c(x - mu, y), verbose = verbose)

    # see https://github.com/easystats/effectsize/issues/476
    n1 <- as.double(length(x))
    n2 <- as.double(length(y))
    n <- c(n1, n2)
    S <- (n1 * n2)

    U1 <- sum(Ry[seq_along(x)]) - n1 * (n1 + 1) / 2
    U2 <- sum(Ry[-seq_along(x)]) - n2 * (n2 + 1) / 2
  }

  u_ <- U1 / S
  f_ <- U2 / S
  r <- u_ - f_
  attr(r, "n") <- n
  r
}


# CI utils ----------------------------------------------------------------

# Two independent samples. With p = P(X > Y) + 0.5 P(X = Y) and r = 2p - 1,
# the CI is Fisher's z (atanh(r) = logit(p) / 2) with the Brunner-Munzel
# variance of p and a t quantile with the Brunner-Munzel (Satterthwaite) df.
# The variance of p is var(u) / n1 + var(v) / n2, with u and v the placement
# values of x and y (Brunner & Munzel, 2000; Neubert & Brunner, 2007).
# When the variance is zero (complete separation, all values tied), the
# Newcombe (2006) score interval is returned.
#' @keywords internal
.rb_ci_two_samples <- function(x, y, r, ci.level) {
  x <- x[!is.na(x)]
  y <- y[!is.na(y)]
  n1 <- length(x)
  n2 <- length(y)

  R12 <- rank(c(x, y))
  u <- (R12[seq_len(n1)] - rank(x)) / n2
  v <- 1 - (R12[n1 + seq_len(n2)] - rank(y)) / n1
  a <- stats::var(u) / n1
  b <- stats::var(v) / n2
  se2 <- a + b

  if (!is.finite(se2) || se2 <= 0) {
    return(.rb_ci_newcombe(mean(u), n1, n2, ci.level))
  }

  df_bm <- se2^2 / (a^2 / (n1 - 1) + b^2 / (n2 - 1))
  crit <- stats::qt(1 - (1 - ci.level) / 2, df_bm)
  tanh(atanh(r) + c(-1, 1) * crit * 2 * sqrt(se2) / (1 - r^2))
}

# Newcombe (2006), method 5: score interval for p with the Hanley-McNeil
# variance, where n1 - 1 and n2 - 1 are replaced by (n1 + n2) / 2 - 1.
#' @keywords internal
.rb_ci_newcombe <- function(p, n1, n2, ci.level) {
  z2 <- stats::qnorm(1 - (1 - ci.level) / 2)^2
  m <- (n1 + n2) / 2 - 1
  g <- function(th) {
    v <- th * (1 - th) / (n1 * n2) * (1 + m * (1 - th) / (2 - th) + m * th / (1 + th))
    (p - th)^2 - z2 * v
  }
  # g() is 0 at th = 0 and 1: keep the search intervals away from them.
  eps <- 1e-9
  lo <- if (p <= 0) 0 else stats::uniroot(g, c(0, min(p, 1 - eps)), tol = 1e-12)$root
  hi <- if (p >= 1) 1 else stats::uniroot(g, c(max(p, eps), 1), tol = 1e-12)$root
  2 * c(lo, hi) - 1
}

# One sample / paired. Zero differences are treated as in `.r_rbs()`: dropped
# (`zeros = "drop"`) or kept (`zeros = "pratt"`). The Pratt estimate is the
# signed rank sum with zeros ranked, which equals the signed count of all
# Walsh averages (including zeros) over n (n + 1) / 2, with n the number of
# differences including zeros. The CI therefore uses the same U-statistic
# on all n differences, where zeros have sign(d_i + d_j) = sign of the other
# difference. With d_1, ..., d_n the differences used, theta = P(d_i + d_j > 0) + 0.5 P(d_i +
# d_j = 0) is estimated by a U-statistic with the Hajek projection
# h_i = mean_{j != i} [I(d_i + d_j > 0) + 0.5 I(d_i + d_j = 0)]. The Hajek
# variance is Var(r) = 16 Var(h) / n; it is multiplied by ((n - 1) / (n - 2))^2
# to give the jackknife variance (WIP/rb_coverage/; Hoeffding, 1948;
# Lee, 1990). The CI is Fisher's z with a t quantile (n - 1 df). When the
# variance is zero, a Wilson score interval for theta with n observations is
# returned.
#' @keywords internal
.rb_ci_paired <- function(d, r, ci.level, zeros = "drop") {
  d <- d[!is.na(d)]
  if (zeros == "drop") {
    d <- d[d != 0]
  }
  n <- length(d)
  if (n == 0L) {
    return(c(NA_real_, NA_real_))
  }

  se2 <- NA_real_
  if (n > 2L) {
    S <- sign(outer(d, d, "+"))
    diag(S) <- NA
    h <- (rowMeans(S, na.rm = TRUE) + 1) / 2
    # jackknife variance of the U-statistic = Hajek variance * ((n - 1) / (n - 2))^2
    se2 <- stats::var(h) / n * ((n - 1) / (n - 2))^2
  }

  prob <- 1 - (1 - ci.level) / 2
  if (!is.finite(se2) || se2 <= 0) {
    z2 <- stats::qnorm(prob)^2
    p <- (r + 1) / 2
    ctr <- (p + z2 / (2 * n)) / (1 + z2 / n)
    hw <- sqrt(z2) * sqrt(p * (1 - p) / n + z2 / (4 * n^2)) / (1 + z2 / n)
    return(pmin(1, pmax(-1, 2 * (ctr + c(-1, 1) * hw) - 1)))
  }

  tanh(atanh(r) + c(-1, 1) * stats::qt(prob, n - 1) * 4 * sqrt(se2) / (1 - r^2))
}
