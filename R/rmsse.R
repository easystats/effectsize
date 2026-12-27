#' Root-Mean-Square Standardized Effect (RMSSE)
#'
#' Compute the root-mean-square standardized effect (RMSSE; Steiger, 2004) for
#' the differences between the means of several groups, with a confidence
#' interval based on the noncentral *F* distribution.
#'
#' @param model A linear model without random effects (`lm` or `aov`), or the
#'   result of [stats::oneway.test()].
#' @param type Type of the sums of squares: `1` (the default), `2`, or `3`.
#'   Types 2 and 3 require the **car** package. See *Type of Sums of Squares* in
#'   [eta_squared()].
#' @param ... Arguments passed to or from other methods.
#' @inheritParams eta_squared
#'
#' @details
#' For an effect with `df` numerator degrees of freedom in a between-subjects
#' design, the RMSSE is
#'
#' \deqn{\psi = \sqrt{\frac{\lambda}{n_\psi \, df}}}{psi = sqrt(lambda / (n_psi * df))}
#'
#' where \eqn{\lambda} is the noncentrality parameter of the *F* statistic (the
#' observed noncentrality \eqn{\hat{\lambda} = df \cdot F}) and \eqn{n_\psi = N
#' / cells} (Steiger, 2004, Equation 18). For a one-way design with *k* groups of
#' equal size, \eqn{\psi} is the square root of the sum of the squared
#' standardized deviations of the group means from the grand mean, divided by
#' \eqn{k - 1}.
#'
#' `rmsse()` counts the combinations of factor levels that are observed in the
#' data. Empty cells are not counted. For nested terms such as `A/B`, the count
#' is therefore the same whether the labels of `B` are reused within each level
#' of `A` or are unique.
#'
#' Note that terms that involve numeric predictors return `NA`.
#'
#' ## Unequal Cell Sizes
#' \eqn{N / cells} is the average cell size. In a one-way design with unequal
#' group sizes, each squared deviation is weighted by the size of its group, as
#' in Cohen's *f*. In unbalanced factorial designs, the result depends on the
#' `type` of the sums of squares.
#'
#' @inheritSection effectsize_CIs Confidence (Compatibility) Intervals (CIs)
#' @inheritSection effectsize_CIs CIs and Significance Tests
#'
#'
#' @return A data frame with the effect size (`RMSSE`) and its confidence
#'   interval (`CI_low` and `CI_high`), one row per model term.
#'
#' @seealso [F_to_rmsse()]
#' @family effect sizes for ANOVAs
#'
#' @references
#' - Steiger, J. H. (2004). Beyond the F test: Effect size confidence intervals
#' and tests of close fit in the analysis of variance and contrast analysis.
#' Psychological Methods, 9(2), 164-182. \doi{10.1037/1082-989X.9.2.164}
#'
#' @examples
#' data("mtcars")
#' mtcars$cyl <- factor(mtcars$cyl)
#' mtcars$am <- factor(mtcars$am)
#'
#' rmsse(aov(mpg ~ cyl, data = mtcars))
#'
#' rmsse(oneway.test(mpg ~ cyl, data = mtcars, var.equal = TRUE))
#'
#' @examplesIf require("car")
#' model <- lm(mpg ~ cyl * am, data = mtcars)
#' rmsse(model, type = 2)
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

#' @export
rmsse.default <- function(
  model,
  ...
) {
  insight::format_error(sprintf(
    "`rmsse()` does not support objects of class `%s`. Pass a fitted linear model instead.",
    class(model)[1]
  ))
}

#' @export
rmsse.anova <- function(
  model,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  insight::format_error(
    "`rmsse()` does not support `anova()` objects. Pass the fitted model instead."
  )
}

#' @export
rmsse.htest <- function(
  model,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  if (!grepl("One-way", model$method, fixed = TRUE)) {
    insight::format_error("'model' is not a one-way test!")
  }

  effectsize(
    model,
    type = "rmsse",
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    ...
  )
}

#' @rdname rmsse
#' @export
rmsse.lm <- function(
  model,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  type = 1,
  ...
) {
  mi <- .get_model_info(model, ...)
  if (
    !isTRUE(mi$is_linear) ||
      mi$link_function != "identity" ||
      mi$is_multivariate ||
      mi$is_mixed
  ) {
    insight::format_error(
      "`rmsse()` supports only univariate linear models without random effects."
    )
  }
  # without an intercept, the first F test compares the means with 0
  if (!insight::has_intercept(model)) {
    insight::format_error("`rmsse()` requires a model with an intercept.")
  }

  tab <- .f_table(model, type = type)
  cells <- .count_cells(model, tab$Parameter)

  if (verbose && anyNA(cells)) {
    insight::format_warning(
      "RMSSE is only defined for terms of factors. Returning `NA` for other terms."
    )
  }

  res <- F_to_rmsse(
    tab$F,
    tab$df,
    stats::df.residual(model),
    n = stats::nobs(model),
    cells = cells,
    ci = ci,
    alternative = alternative,
    verbose = FALSE
  )
  out <- cbind(Parameter = tab$Parameter, res)
  attr(out, "ci") <- attr(res, "ci")
  attr(out, "ci_method") <- attr(res, "ci_method")
  attr(out, "alternative") <- attr(res, "alternative")
  attr(out, "anova_type") <- attr(tab, "anova_type")
  class(out) <- unique(c(
    "effectsize_anova",
    "effectsize_table",
    "see_effectsize_table",
    class(out)
  ))

  if (verbose && attr(out, "anova_type") == 1 && nrow(out) > 1L) {
    insight::format_warning(
      paste(
        "Effect sizes are based on Type I (sequential) sums of squares,",
        "which depend on the order of the terms in the model."
      ),
      "Use `type = 2` or `type = 3` for Type II or III sums of squares."
    )
  }

  out
}

# F statistics and degrees of freedom of all terms of a linear model
#' @keywords internal
.f_table <- function(model, type = 1) {
  type <- match(toupper(as.character(type)), c("1", "2", "3", "I", "II", "III"))
  if (length(type) != 1L || is.na(type)) {
    insight::format_error("`type` must be 1, 2, or 3.")
  }
  type <- (type - 1) %% 3 + 1

  # a `glm` with a Gaussian family does not give an F test by default
  is_glm <- inherits(model, "glm")
  if (type == 1) {
    anova_args <- c(list(model), if (is_glm) list(test = "F"))
    tab <- do.call(stats::anova, anova_args)
  } else {
    insight::check_if_installed(
      "car",
      "for Type II and Type III sums of squares"
    )
    anova_args <- c(
      list(model, type = type),
      if (is_glm) list(test.statistic = "F")
    )
    tab <- do.call(car::Anova, anova_args)
  }

  tab <- tab[
    !rownames(tab) %in% c("NULL", "(Intercept)", "Residuals"),
    ,
    drop = FALSE
  ]
  if (nrow(tab) == 0L) {
    insight::format_error("The model has no predictors.")
  }
  out <- data.frame(
    Parameter = rownames(tab),
    F = tab[[grep("^F", colnames(tab))]],
    df = tab[["Df"]]
  )
  attr(out, "anova_type") <- type
  out
}

# Number of observed cells of each term, NA for terms with numeric predictors
#' @keywords internal
.count_cells <- function(model, terms) {
  fac <- attr(stats::terms(model), "factors")
  mf <- stats::model.frame(model)
  # observations with zero weight are not part of the sample
  w <- mf[["(weights)"]]
  if (!is.null(w)) {
    mf <- mf[w != 0, , drop = FALSE]
  }
  is_fac <- vapply(
    mf,
    function(x) is.factor(x) || is.character(x) || is.logical(x),
    logical(1)
  )

  vapply(
    terms,
    function(term) {
      vars <- rownames(fac)[fac[, term] > 0]
      if (all(is_fac[vars])) as.numeric(nrow(unique(mf[vars]))) else NA_real_
    },
    numeric(1)
  )
}
