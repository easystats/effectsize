#' Bootstrap Confidence Intervals for Any Effect Size
#'
#' Compute a percentile bootstrap confidence interval for an effect size by
#' resampling the rows of the data, or the levels of a random grouping variable,
#' with replacement (Efron & Tibshirani, 1993; Davison & Hinkley, 1997).
#'
#' @param data A data frame.
#' @param fun An effect size function that has a `data` argument, such as
#'   [cohens_d()], [rank_biserial()] or [repeated_measures_d()]. It must return
#'   a single effect size, either as an `effectsize_table` or as a number.
#' @param ... Arguments passed to `fun`, such as a formula. `ci` and
#'   `alternative` set the bootstrap CI and are not passed to `fun`.
#' @param group Optional name of one column in `data` that defines a random
#'   grouping variable, such as a participant ID. The levels of `group` are
#'   resampled with replacement, and each sampled level keeps all its rows. Each
#'   sampled level is relabeled, so `fun` treats a level sampled twice as two
#'   units. For nested designs, give the highest level (the level whose units
#'   were sampled independently), such as the school for pupils in classes in
#'   schools. Crossed random factors, such as participants and items, are not
#'   supported.
#' @param strata Optional names of columns in `data` that define fixed grouping
#'   variables, such as the groups of a between-subjects design. Rows, or levels
#'   of `group`, are resampled within each stratum, which keeps the size of each
#'   stratum fixed.
#' @param ci Confidence Interval (CI) level. Use `NULL` for no CI.
#' @param alternative Confidence interval type. `"two.sided"` (the default)
#'   computes both bounds, `"greater"` computes a one-sided lower bound, and
#'   `"less"` computes a one-sided upper bound.
#' @param iterations Number of bootstrap resamples.
#'
#' @details
#' On each of the `iterations` resamples, `fun` is called as
#' `fun(..., data = <resample>, ci = NULL)`. `ci = NULL` is passed only if `fun`
#' has a `ci` argument. The point estimate is `fun()` on the full `data`. The CI
#' is the percentile interval of the bootstrap estimates, computed with
#' [boot::boot.ci()]. Messages of `fun` are shown once, for the point estimate.
#'
#' Use `strata` when `fun` needs observations from every group in each
#' resample, such as the two groups of [cohens_d()]. Use `group` for repeated
#' measures or clustered data, so that the observations of a participant or a
#' cluster stay together. With both, each level of `group` must belong to a
#' single stratum.
#'
#' Rows with missing values in the `group` or `strata` columns are dropped, with
#' a message, before the point estimate and the resampling.
#'
#' @return A data frame with the effect size and its bootstrap CI (`CI_low` and
#'   `CI_high`), of class `effectsize_table`.
#'
#' @seealso [cohens_d()], [rank_biserial()], [repeated_measures_d()]
#'
#' @examples
#' \donttest{
#' # Resample within the levels of `am`, so each resample has both groups
#' mtcars$am <- factor(mtcars$am)
#' set.seed(1)
#' bootstrap_es(mtcars, cohens_d, mpg ~ am, strata = "am", iterations = 500)
#'
#' # Resample participants with all their trials
#' data("rouder2016")
#' set.seed(1)
#' bootstrap_es(
#'   rouder2016,
#'   repeated_measures_d,
#'   rt ~ cond | id,
#'   group = "id",
#'   iterations = 200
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
  group = NULL,
  strata = NULL,
  ci = 0.95,
  alternative = "two.sided",
  iterations = 1000
) {
  insight::check_if_installed("boot", "for estimating bootstrap CIs")
  alternative <- .match.alt(alternative)
  data <- as.data.frame(data)
  fun <- match.fun(fun)

  not_found <- setdiff(c(group, strata), colnames(data))
  if (length(not_found)) {
    insight::format_error(
      paste0("Column(s) not found in `data`: ", toString(not_found), ".")
    )
  }

  if (length(group) > 1L) {
    insight::format_error(
      "`group` must name exactly one column.",
      "For nested designs, give the highest level (the level whose units were sampled independently)."
    )
  }

  # the estimate and the resamples use the same rows
  if (length(c(group, strata))) {
    keep <- stats::complete.cases(data[c(group, strata)])
    if (!all(keep)) {
      insight::format_alert(paste0(
        "Dropped ",
        sum(!keep),
        " row(s) with missing values in `group` or `strata`."
      ))
      data <- data[keep, , drop = FALSE]
    }
  }

  .fun <- if ("ci" %in% names(formals(fun))) {
    function(.d) fun(..., data = .d, ci = NULL)
  } else {
    function(.d) fun(..., data = .d)
  }

  est <- .fun(data)
  out <- .bootstrap_es_table(est)
  # messages of `fun` are shown once, for the point estimate
  .es <- function(.d) suppressMessages(.bootstrap_es_table(.fun(.d))[[1]])

  if (.test_ci(ci)) {
    ci.level <- .adjust_ci(ci, alternative)
    strata_id <- if (is.null(strata)) {
      rep(1L, nrow(data))
    } else {
      as.integer(interaction(data[strata], drop = TRUE))
    }

    if (is.null(group)) {
      boot_res <- boot::boot(
        data = data,
        statistic = function(.d, .i) .es(.d[.i, , drop = FALSE]),
        R = iterations,
        strata = strata_id
      )
    } else {
      # resample the levels of `group`; each keeps all its rows
      rows <- split(seq_len(nrow(data)), data[[group]], drop = TRUE)
      unit_strata <- lapply(rows, function(r) unique(strata_id[r]))
      if (any(lengths(unit_strata) > 1L)) {
        insight::format_error(
          "Each level of `group` must belong to a single level of `strata`."
        )
      }

      boot_res <- boot::boot(
        data = seq_along(rows),
        statistic = function(.u, .i) {
          sel <- rows[.u[.i]]
          .d <- data[unlist(sel, use.names = FALSE), , drop = FALSE]
          # relabel, so a level sampled twice counts as two units
          copy <- rep(seq_along(sel), lengths(sel))
          .d[[group]] <- paste(.d[[group]], copy, sep = "_")
          .es(.d)
        },
        R = iterations,
        strata = unlist(unit_strata, use.names = FALSE)
      )
    }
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


#' @keywords internal
.bootstrap_es_table <- function(est) {
  if (!is.data.frame(est)) {
    if (!is.numeric(est) || length(est) != 1L) {
      insight::format_error(
        "`fun` must return a single effect size, as a number or a data frame."
      )
    }
    return(data.frame(Effect_size = as.numeric(est)))
  }
  if (nrow(est) != 1L) {
    insight::format_error(
      "`fun` must return a single effect size, but it returned several rows."
    )
  }
  es_name <- get_effectsize_name(colnames(est))
  if (length(es_name) == 0L) {
    es_name <- colnames(est)[vapply(est, is.numeric, logical(1))]
  }
  as.data.frame(est)[es_name[1]]
}
