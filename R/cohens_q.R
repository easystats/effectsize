#' Cohen's *q*: Effect Size for the Difference Between Two Correlations
#'
#' Cohen's *q* is the difference between two Fisher *z*-transformed
#' correlation coefficients, \eqn{q = \mathrm{atanh}(r_1) - \mathrm{atanh}(r_2)}.
#' It is an effect size for the difference between correlations from two
#' independent samples (Cohen, 1988, chapter 4).
#'
#' @param r1,r2 Correlation coefficients (numeric vectors, values strictly
#'   between -1 and 1) of the two independent samples. Recycled to a common
#'   length.
#' @param n1,n2 Sample sizes of the two samples (greater than 3). Required for
#'   the confidence interval. If either is `NULL`, no CI is returned.
#' @inheritParams cohens_g
#' @param ... Ignored.
#'
#' @details
#' Since the Fisher *z*-transformation is the variance-stabilizing
#' transformation of a correlation coefficient, the sampling variance of *q*
#' for independent samples is \eqn{1/(n_1 - 3) + 1/(n_2 - 3)} (Cohen, 1988;
#' Fisher, 1921). The CI is the normal-theory interval
#' \eqn{q \pm z_{1-\alpha/2} \sqrt{1/(n_1 - 3) + 1/(n_2 - 3)}}.
#'
#' The function does not apply to correlations from dependent samples (e.g.,
#' overlapping correlations from the same participants), whose sampling
#' variance includes a covariance term.
#'
#' Cohen's conventions for *q* are 0.1 (small), 0.3 (medium) and 0.5 (large),
#' see [interpret_cohens_q()].
#'
#' @inheritSection effectsize_CIs CIs and Significance Tests
#' @inheritSection print.effectsize_table Plotting with `see`
#'
#' @return A data frame with the effect size (`Cohens_q`) and its CIs (`CI_low`
#'   and `CI_high`).
#'
#' @seealso [interpret_cohens_q()], [stats::cor.test()]
#'
#' @references
#' - Cohen, J. (1988). Statistical power analysis for the behavioral sciences
#' (2nd Ed.). New York: Routledge.
#'
#' - Fisher, R. A. (1921). On the "probable error" of a coefficient of
#' correlation deduced from a small sample. Metron, 1, 3-32.
#'
#' @examples
#' # correlation of 0.5 in a sample of 100, and of 0.3 in a sample of 120
#' cohens_q(0.5, 0.3, n1 = 100, n2 = 120)
#'
#' # without sample sizes, no CI is available
#' cohens_q(0.5, 0.3)
#'
#' interpret_cohens_q(cohens_q(0.5, 0.3)$Cohens_q)
#'
#' @export
cohens_q <- function(
  r1,
  r2,
  n1 = NULL,
  n2 = NULL,
  ci = 0.95,
  alternative = "two.sided",
  ...
) {
  alternative <- .match.alt(alternative)

  if (
    !is.numeric(r1) || !is.numeric(r2) || anyNA(c(r1, r2)) || any(abs(c(r1, r2)) >= 1)
  ) {
    insight::format_error(
      "`r1` and `r2` must be numeric, without missing values, and strictly between -1 and 1."
    )
  }

  out <- data.frame(Cohens_q = atanh(r1) - atanh(r2))

  has_n <- !is.null(n1) && !is.null(n2)
  if (has_n && (!is.numeric(n1) || !is.numeric(n2) || any(c(n1, n2) <= 3))) {
    insight::format_error("`n1` and `n2` must be numeric and greater than 3.")
  }

  if (.test_ci(ci) && has_n) {
    out$CI <- ci
    ci.level <- .adjust_ci(ci, alternative)
    alpha <- 1 - ci.level

    se <- sqrt(1 / (n1 - 3) + 1 / (n2 - 3))
    Zc <- stats::qnorm(alpha / 2, lower.tail = FALSE)
    out$CI_low <- out$Cohens_q - Zc * se
    out$CI_high <- out$Cohens_q + Zc * se

    ci_method <- list(method = "normal")
    out <- .limit_ci(out, alternative, -Inf, Inf)
  } else {
    ci_method <- alternative <- ci <- NULL
  }

  class(out) <- c("effectsize_table", "see_effectsize_table", class(out))
  attr(out, "ci") <- ci
  attr(out, "ci_method") <- ci_method
  attr(out, "approximate") <- FALSE
  attr(out, "alternative") <- alternative
  out
}
