#' Bootstrap Confidence Intervals for Any Effect Size
#'
#' Compute a percentile bootstrap confidence interval for any effect size
#' function that takes a data frame, by resampling its rows (Efron &
#' Tibshirani, 1993; Davison & Hinkley, 1997).
#'
#' @param data A data frame. Rows (cases) are resampled with replacement.
#' @param fun A function that takes a data frame as its only required argument
#'   and returns a single effect size, either as a number or as an
#'   `effectsize_table` (the first column is used). Any extra arguments are
#'   passed through `...`.
#' @param ... Further arguments passed to `fun`.
#' @param strata Optional name of a column in `data`. If given, rows are
#'   resampled within the levels of this column, which keeps group sizes fixed.
#' @inheritParams rank_epsilon_squared
#'
#' @details
#' `fun` is evaluated on `iterations` resampled data sets. The CI is the
#' percentile interval of the bootstrap estimates, computed by
#' [boot::boot.ci()]. The point estimate is `fun(data)`. Set the `ci` argument
#' of the effect size function to `NULL` inside `fun` to avoid computing its
#' own CIs for each resample.
#' Use `strata` when `fun` requires observations from every group in each
#' resample.
#'
#' @return A data frame with the effect size and its bootstrap CI (`CI_low` and
#'   `CI_high`), of class `effectsize_table`.
#'
#' @seealso [cohens_d()], [rank_biserial()], [eta_squared()]
#'
#' @examples
#' \donttest{
#' set.seed(1)
#' bootstrap_es(
#'   mtcars,
#'   function(d) cor(d$mpg, d$wt),
#'   iterations = 500
#' )
#'
#' # Keep both groups in each resample for Cohen's d.
#' mtcars$am <- factor(mtcars$am)
#' bootstrap_es(
#'   mtcars,
#'   function(d) cohens_d(mpg ~ am, data = d, ci = NULL),
#'   strata = "am",
#'   iterations = 500
#' )
#' }
#'
#' @references
#' - Davison, A. C., & Hinkley, D. V. (1997). Bootstrap methods and their
#' application. Cambridge University Press. \doi{10.1017/CBO9780511802843}
#'
#' - Efron, B., & Tibshirani, R. J. (1993). An introduction to the bootstrap.
#' Chapman & Hall.
#'
#' @export
bootstrap_es <- function(
  data,
  fun,
  ...,
  strata = NULL,
  ci = 0.95,
  alternative = "two.sided",
  iterations = 1000
) {
  insight::check_if_installed("boot", "for estimating bootstrap CIs")
  alternative <- .match.alt(alternative)
  data <- as.data.frame(data)

  .es1 <- function(.d) {
    res <- fun(.d, ...)
    if (inherits(res, "data.frame")) res <- res[[1]]
    as.numeric(res)[1]
  }

  est <- fun(data, ...)
  out <- if (inherits(est, "data.frame")) {
    est[1]
  } else {
    data.frame(Effect_size = as.numeric(est)[1])
  }
  out <- as.data.frame(out)

  if (.test_ci(ci)) {
    ci.level <- .adjust_ci(ci, alternative)
    strata_var <- if (is.null(strata)) rep(1L, nrow(data)) else data[[strata]]

    boot_res <- boot::boot(
      data = data,
      statistic = function(.d, .i) .es1(.d[.i, , drop = FALSE]),
      R = iterations,
      strata = strata_var
    )
    bCI <- .boot_percentile_ci(boot_res, ci.level)

    out$CI <- ci
    out$CI_low <- bCI[1]
    out$CI_high <- bCI[2]
    out <- .limit_ci(out, alternative, -Inf, Inf)
    ci_method <- list(method = "percentile bootstrap", iterations = iterations)
  } else {
    ci_method <- alternative <- NULL
  }

  class(out) <- c("effectsize_table", "see_effectsize_table", class(out))
  attr(out, "ci") <- ci
  attr(out, "ci_method") <- ci_method
  attr(out, "approximate") <- FALSE
  attr(out, "alternative") <- alternative
  out
}
