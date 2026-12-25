#' Root-Mean-Square Standardized Effect (RMSSE)
#'
#' Compute the root-mean-square standardized effect (RMSSE; Steiger, 2004) for
#' the differences between the means of several groups, with a confidence
#' interval based on the noncentral *F* distribution.
#'
#' @param model A fixed-effects linear model (`lm`, `aov`), or a formula
#'   (fitted with [stats::lm()] on `data`). All terms of interest must be
#'   factors; terms that involve numeric predictors return `NA`.
#' @param data A data frame, used only if `model` is a formula.
#' @param f,df,df_error The *F* statistic and its numerator and denominator
#'   degrees of freedom.
#' @param n Total sample size.
#' @param cells Number of cells (or levels) that define the effect: the number
#'   of groups for a one-way design, and the number of combinations of the levels
#'   of all factors involved in the effect for an interaction.
#' @param ci Confidence Interval (CI) level.
#' @param alternative A character string specifying the alternative hypothesis;
#'   Controls the type of CI returned: `"greater"` (default) or `"less"`
#'   (one-sided CI), or `"two.sided"` (two-sided CI). Partial matching is
#'   allowed (e.g., `"g"`, `"l"`, `"two"`...). See *One-Sided CIs* in
#'   [effectsize_CIs].
#' @param verbose Toggle warnings and messages on or off.
#' @param ... Arguments passed to or from other methods.
#'
#' @details
#' For an effect with `df` numerator degrees of freedom in a between-subjects
#' design with equal cell sizes, the RMSSE is
#'
#' \deqn{\psi = \sqrt{\frac{\lambda}{n_\psi \, df}}}{psi = sqrt(lambda / (n_psi * df))}
#'
#' where \eqn{\lambda} is the noncentrality parameter of the *F* statistic and
#' \eqn{n_\psi = N / cells} (Steiger, 2004, Equation 18). For a one-way design
#' with *k* groups, \eqn{\psi} is the square root of the average squared
#' standardized deviation of the *k* group means from the grand mean, divided by
#' \eqn{k - 1} instead of \eqn{k}.
#'
#' The point estimate uses the observed noncentrality
#' \eqn{\hat{\lambda} = df \cdot F}. The CI is obtained by finding the
#' noncentrality parameters of the noncentral *F* distribution for which the
#' observed *F* is the upper and lower quantile, and transforming the limits
#' with the equation above (Steiger, 2004, Equation 18 and Examples 3, 5 and
#' 6).
#'
#' `rmsse()` counts the combinations of factor levels that are observed in the
#' data. Empty cells are not counted. For nested terms such as `A/B`, the count
#' is therefore the same whether the labels of `B` are reused within each level
#' of `A` or are unique.
#'
#' The equation assumes equal cell sizes. `rmsse()` uses sequential
#' ([stats::anova()]) *F* tests and `N / cells` as the per-cell sample size, so
#' results for unbalanced or non-orthogonal designs are approximate.
#'
#' Cohen's *q* (a difference between correlations) is not covered here; see
#' <https://github.com/easystats/correlation/issues/264>.
#'
#' @inheritSection effectsize_CIs Confidence (Compatibility) Intervals (CIs)
#' @inheritSection effectsize_CIs CIs and Significance Tests

#'
#' @return A data frame with the effect size (`RMSSE`) and its confidence
#'   interval (`CI_low` and `CI_high`), one row per model term.
#'
#' @family effect sizes for ANOVAs
#'
#' @examples
#' # Steiger (2004), Example 3: four groups of n = 20 and F(3, 76) = 5.
#' F_to_rmsse(5, df = 3, df_error = 76, n = 80, cells = 4, ci = 0.95,
#'   alternative = "two.sided")
#'
#' rmsse(mpg ~ factor(cyl), data = mtcars)
#'
#' model <- aov(yield ~ N * P, data = within(npk, {
#'   N <- factor(N)
#'   P <- factor(P)
#' }))
#' rmsse(model)
#'
#' @references
#' - Steiger, J. H. (2004). Beyond the F test: Effect size confidence intervals
#' and tests of close fit in the analysis of variance and contrast analysis.
#' Psychological Methods, 9(2), 164-182. \doi{10.1037/1082-989X.9.2.164}
#'
#' @export
rmsse <- function(
  model,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  UseMethod("rmsse")
}

#' @rdname rmsse
#' @export
rmsse.formula <- function(
  model,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...,
  data = NULL
) {
  if (is.null(data)) {
    insight::format_error("`data` must be provided when `model` is a formula.")
  }
  # evaluate call in a way that keeps the formula environment
  fit <- stats::lm(model, data = data)
  rmsse.lm(fit, ci = ci, alternative = alternative, verbose = verbose, ...)
}

#' @rdname rmsse
#' @export
rmsse.lm <- function(
  model,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  if (inherits(model, c("glm", "mlm"))) {
    insight::format_error("`rmsse()` supports only univariate linear models.")
  }

  tab <- as.data.frame(stats::anova(model))
  tab$Parameter <- rownames(tab)
  tab <- tab[tab$Parameter != "Residuals", , drop = FALSE]
  df_error <- stats::df.residual(model)
  n <- stats::nobs(model)

  # Number of cells per term; NA if a term includes a numeric predictor
  trms <- stats::terms(model)
  fac <- attr(trms, "factors")
  mf <- stats::model.frame(model)
  is_fac <- vapply(
    mf,
    function(x) is.factor(x) || is.character(x) || is.logical(x),
    logical(1)
  )
  # rows with zero weight are not observations (they are not part of `n`)
  obs <- if (is.null(model$weights)) mf else mf[model$weights != 0, , drop = FALSE]
  cells <- vapply(
    tab$Parameter,
    function(term) {
      vars <- rownames(fac)[fac[, term] > 0]
      if (all(vars %in% names(is_fac)) && all(is_fac[vars])) {
        # observed combinations, so that empty and nested cells are correct
        as.numeric(nrow(unique(obs[vars])))
      } else {
        NA_real_
      }
    },
    numeric(1)
  )

  if (verbose && anyNA(cells)) {
    insight::format_warning(
      "RMSSE is only defined for terms of factors. Returning `NA` for other terms."
    )
  }

  out <- F_to_rmsse(
    tab[["F value"]],
    tab[["Df"]],
    df_error,
    n = n,
    cells = cells,
    ci = ci,
    alternative = alternative,
    verbose = FALSE
  )
  out <- cbind(Parameter = tab$Parameter, out)
  rownames(out) <- NULL
  class(out) <- c("effectsize_table", "see_effectsize_table", "data.frame")
  attr(out, "ci") <- ci
  attr(out, "ci_method") <- if (.test_ci(ci)) {
    list(method = "ncp", distribution = "F")
  }
  attr(out, "alternative") <- if (.test_ci(ci)) {
    .match.alt(alternative, FALSE)
  }
  out
}

#' @rdname rmsse
#' @export
F_to_rmsse <- function(
  f,
  df,
  df_error,
  n,
  cells = df + 1,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  alternative <- .match.alt(alternative, FALSE)

  # n_psi: sample size per level of the effect (Steiger, 2004, Eq. 18)
  n_psi <- (n / cells) * df
  res <- data.frame(RMSSE = sqrt(pmax(0, f) * df / n_psi))

  if (.test_ci(ci)) {
    res$CI <- ci
    ci.level <- .adjust_ci(ci, alternative)

    f <- rep_len(f, nrow(res))
    df <- rep_len(df, nrow(res))
    df_error <- rep_len(df_error, nrow(res))
    ncp <- t(vapply(
      seq_along(f),
      function(i) .get_ncp_F(pmax(0, f[i]), df[i], df_error[i], ci.level),
      numeric(2)
    ))
    ncp <- matrix(ncp, ncol = 2)

    if (isTRUE(verbose) && anyNA(ncp[!is.na(n_psi), , drop = FALSE])) {
      insight::format_warning(
        "Some CIs could not be estimated due to non-finite F, df, or df_error values."
      )
    }

    res$CI_low <- sqrt(ncp[, 1] / n_psi)
    res$CI_high <- sqrt(ncp[, 2] / n_psi)

    ci_method <- list(method = "ncp", distribution = "F")
    res <- .limit_ci(res, alternative, 0, Inf)
  } else {
    ci_method <- alternative <- NULL
  }

  class(res) <- c("effectsize_table", "see_effectsize_table", class(res))
  attr(res, "ci") <- ci
  attr(res, "ci_method") <- ci_method
  attr(res, "alternative") <- alternative
  res
}
