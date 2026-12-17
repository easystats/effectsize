#' \eqn{\eta^2} and Other Effect Size for ANOVA
#'
#' Functions to compute effect size measures for ANOVAs, such as Eta-
#' (\eqn{\eta}), Omega- (\eqn{\omega}) and Epsilon- (\eqn{\epsilon}) squared,
#' and Cohen's f (or their partialled versions) for ANOVA tables. These indices
#' represent an estimate of how much variance in the response variables is
#' accounted for by the explanatory variable(s).
#' \cr\cr
#' When passing models, effect sizes are computed using the sums of squares
#' obtained from `anova(model)` which might not always be appropriate. See
#' details.
#'
#' @param model An ANOVA table (or an ANOVA-like table, e.g., outputs from
#'   `parameters::model_parameters`), or a statistical model for which such a
#'   table can be extracted. See details.
#' @param partial If `TRUE`, return partial indices.
#' @param generalized A character vector of observed (non-manipulated) variables
#'   to be used in the estimation of a generalized Eta Squared or Omega Squared
#'   (Olejnik & Algina, 2003). Can also be `TRUE`, in which case the generalized
#'   index is estimated assuming *none* of the variables are observed (all are
#'   manipulated). (For `afex_aov` models, when `TRUE`, the observed variables
#'   are extracted automatically from the fitted model, if they were provided
#'   during fitting.) CIs are not available for generalized indices. See
#'   details.
#' @param verbose Toggle warnings and messages on or off.
#' @inheritParams chisq_to_phi
#' @param ... Arguments passed to or from other methods.
#'   - Can be `include_intercept = TRUE` to include the effect size for the intercept (when it is included in the ANOVA table).
#'   - For Bayesian models, arguments passed to `ss_function`.
#'
#' @return
#' A data frame with the effect size(s) between 0-1 (`Eta2`, `Epsilon2`,
#' `Omega2`, `Cohens_f` or `Cohens_f2`, possibly with the `partial` or
#' `generalized` suffix), and their CIs (`CI_low` and `CI_high`).
#' \cr\cr
#' For `eta_squared_posterior()`, a data frame containing the ppd of the Eta
#' squared for each fixed effect, which can then be passed to
#' [bayestestR::describe_posterior()] for summary stats.
#'
#' @details
#'
#' For `aov` (or `lm`), `aovlist` and `afex_aov` models, and for `anova` objects
#' that provide Sums-of-Squares, the effect sizes are computed directly using
#' Sums-of-Squares. (For `maov` (or `mlm`) models, effect sizes are computed for
#' each response separately.)
#' \cr\cr
#' For other ANOVA tables and models (converted to ANOVA-like tables via
#' `anova()` methods), effect sizes are approximated via test statistic
#' conversion of the omnibus *F* statistic provided by the (see [`F_to_eta2()`]
#' for more details.)
#'
#' ## Type of Sums of Squares
#' When `model` is a statistical model, the sums of squares (or *F* statistics)
#' used for the computation of the effect sizes are based on those returned by
#' `anova(model)`. Different models have different default output type. For
#' example, for `aov` and `aovlist` these are *type-1* sums of squares, but for
#' `lmerMod` (and `lmerModLmerTest`) these are *type-3* sums of squares. Make
#' sure these are the sums of squares you are interested in. You might want to
#' convert your model to an ANOVA(-like) table yourself and then pass the result
#' to `eta_squared()`. See examples below for use of `car::Anova()` and the
#' `afex` package.
#' \cr\cr
#' For type 3 sum of squares, it is generally recommended to fit models with
#' *orthogonal factor weights* (e.g., `contr.sum`) and *centered covariates*,
#' for sensible results. See examples and the `afex` package.
#'
#' ## Un-Biased Estimate of Eta
#' Both ***Omega*** and ***Epsilon*** are unbiased estimators of the
#' population's ***Eta***, which is especially important is small samples. But
#' which to choose?
#' \cr\cr
#' Though Omega is the more popular choice (Albers and Lakens, 2018), Epsilon is
#' analogous to adjusted R2 (Allen, 2017, p. 382), and has been found to be less
#' biased (Carroll & Nordholm, 1975).
#'
#' ## Generalized Eta and Omega Squared
#' Generalized indices (Olejnik & Algina, 2003) keep the variance of observed
#' (measured, non-manipulated) factors and of subjects in the denominator, so
#' that values are comparable across between-subjects and repeated-measures
#' designs. Let \eqn{M} be the set of effects that involve an observed
#' variable, and let \eqn{\delta = 0} if the effect involves an observed
#' variable and 1 otherwise. Generalized Eta Squared is
#' \eqn{SS_{effect} / (\delta SS_{effect} + \sum_{M} SS_{M} + \sum
#' SS_{error})}, where the last sum runs over all error terms (the residuals,
#' or the subject and subject-by-effect terms of repeated-measures designs).
#' \cr\cr
#' Generalized Omega Squared (Olejnik & Algina, 2003, Equation 7) is
#' \eqn{SS^*_{effect} / (\delta SS^*_{effect} + \sum_{M} SS^*_{M} + N
#' MS_{cells})}, where \eqn{SS^*_{x} = SS_{x} - df_{x} MS_{error(x)}},
#' \eqn{MS_{error(x)}} is the mean square of the error term used to test
#' \eqn{x}, \eqn{N} is the number of observations, and \eqn{MS_{cells}} is the
#' pooled mean square of all error terms (their summed sums of squares divided
#' by their summed degrees of freedom). In between-subjects designs, both
#' \eqn{MS_{error(x)}} and \eqn{MS_{cells}} are the residual mean square. In
#' repeated-measures designs, \eqn{MS_{cells}} estimates the variance due to
#' subjects, subject-by-effect interactions, and error, which assumes one
#' observation per subject in each cell of the design (aggregate trial-level
#' data before fitting the model). Negative estimates are truncated at 0. When
#' all factors are observed, generalized Omega Squared equals (non-partial)
#' Omega Squared. For ANOVA tables without sums of squares, a warning is given
#' and the non-generalized estimate is returned.
#' \cr\cr
#' CIs are computed by inverting the non-central *F* distribution of the
#' effect's *F* test. Its noncentrality parameter determines the partial
#' indices. The denominators of generalized indices also contain the variance
#' of observed factors and of subjects, which this parameter does not
#' determine. Therefore, CI bounds are `NA` for generalized indices (with a
#' warning). In one-way between-subjects designs, the generalized index equals
#' the non-partial index, which is returned with its CI. In between-subjects
#' designs without observed variables, generalized indices equal partial
#' indices, so `partial = TRUE` gives the same estimates with CIs. Generalized
#' Epsilon Squared is not implemented, because no published formula exists.
#'
#' ## Cohen's f
#' Cohen's f can take on values between zero, when the population means are all
#' equal, and an indefinitely large number as standard deviation of means
#' increases relative to the average standard deviation within each group.
#' \cr\cr
#' When comparing two models in a sequential regression analysis, Cohen's f for
#' R-square change is the ratio between the increase in R-square
#' and the percent of unexplained variance.
#' \cr\cr
#' Cohen has suggested that the values of 0.10, 0.25, and 0.40 represent small,
#' medium, and large effect sizes, respectively.
#'
#' ## Eta Squared from Posterior Predictive Distribution
#' For Bayesian models (fit with `brms` or `rstanarm`),
#' `eta_squared_posterior()` simulates data from the posterior predictive
#' distribution (ppd) and for each simulation the Eta Squared is computed for
#' the model's fixed effects. This means that the returned values are the
#' population level effect size as implied by the posterior model (and not the
#' effect size in the sample data). See [rstantools::posterior_predict()] for
#' more info.
#'
#' @inheritSection effectsize_CIs Confidence (Compatibility) Intervals (CIs)
#' @inheritSection effectsize_CIs CIs and Significance Tests
#' @inheritSection print.effectsize_table Plotting with `see`
#'
#' @seealso [F_to_eta2()]
#' @family effect sizes for ANOVAs
#'
#' @examples
#' data(mtcars)
#' mtcars$am_f <- factor(mtcars$am)
#' mtcars$cyl_f <- factor(mtcars$cyl)
#'
#' model <- aov(mpg ~ am_f * cyl_f, data = mtcars)
#'
#' (eta2 <- eta_squared(model))
#'
#' # More types:
#' eta_squared(model, partial = FALSE)
#' eta_squared(model, generalized = "cyl_f")
#' omega_squared(model)
#' omega_squared(model, generalized = "cyl_f")
#' epsilon_squared(model)
#' cohens_f(model)
#'
#' model0 <- aov(mpg ~ am_f + cyl_f, data = mtcars) # no interaction
#' cohens_f_squared(model0, model2 = model)
#'
#' ## Interpretation of effect sizes
#' ## ------------------------------
#'
#' interpret_omega_squared(0.10, rules = "field2013")
#' interpret_eta_squared(0.10, rules = "cohen1992")
#' interpret_epsilon_squared(0.10, rules = "cohen1992")
#'
#' interpret(eta2, rules = "cohen1992")
#'
#' @examplesIf require("see") && interactive()
#' plot(eta2) # Requires the {see} package
#'
#' @examplesIf require("car")
#' # Recommended: Type-2 or -3 effect sizes + effects coding
#' # -------------------------------------------------------
#' contrasts(mtcars$am_f) <- contr.sum
#' contrasts(mtcars$cyl_f) <- contr.sum
#'
#' model <- aov(mpg ~ am_f * cyl_f, data = mtcars)
#' model_anova <- car::Anova(model, type = 3)
#'
#' epsilon_squared(model_anova)
#'
#' @examplesIf require("car") && require("afex")
#' # afex takes care of both type-3 effects and effects coding:
#' data(obk.long, package = "afex")
#' model <- afex::aov_car(value ~ gender + Error(id / (phase * hour)),
#'   data = obk.long, observed = "gender"
#' )
#'
#' omega_squared(model)
#' eta_squared(model, generalized = TRUE) # observed vars are pulled from the afex model.
#'
#' @examplesIf require("lmerTest") && require("lme4") && FALSE
#' ## Approx. effect sizes for mixed models
#' ## -------------------------------------
#' model <- lme4::lmer(mpg ~ am_f * cyl_f + (1 | vs), data = mtcars)
#' omega_squared(model)
#'
#' @examplesIf require(rstanarm) && require(bayestestR) && require(car) && interactive()
#' ## Bayesian Models (PPD)
#' ## ---------------------
#' fit_bayes <- rstanarm::stan_glm(
#'   mpg ~ factor(cyl) * wt + qsec,
#'   data = mtcars, family = gaussian(),
#'   refresh = 0
#' )
#'
#' es <- eta_squared_posterior(fit_bayes,
#'   verbose = FALSE,
#'   ss_function = car::Anova, type = 3
#' )
#' bayestestR::describe_posterior(es, test = NULL)
#'
#'
#' # compare to:
#' fit_freq <- lm(mpg ~ factor(cyl) * wt + qsec,
#'   data = mtcars
#' )
#' aov_table <- car::Anova(fit_freq, type = 3)
#' eta_squared(aov_table)
#'
#' @return A data frame containing the effect size values and their confidence
#'   intervals.
#'
#' @references
#' - Albers, C., and Lakens, D. (2018). When power analyses based on pilot data
#' are biased: Inaccurate effect size estimators and follow-up bias. Journal of
#' experimental social psychology, 74, 187-195.
#'
#' - Allen, R. (2017). Statistics and Experimental Design for Psychologists: A
#' Model Comparison Approach. World Scientific Publishing Company.
#'
#' - Carroll, R. M., & Nordholm, L. A. (1975). Sampling Characteristics of
#' Kelley's epsilon and Hays' omega. Educational and Psychological Measurement,
#' 35(3), 541-554.
#'
#' - Kelley, T. (1935) An unbiased correlation ratio measure. Proceedings of the
#' National Academy of Sciences. 21(9). 554-559.
#'
#' - Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
#' statistics: measures of effect size for some common research designs.
#' Psychological methods, 8(4), 434.
#'
#' - Steiger, J. H. (2004). Beyond the F test: Effect size confidence intervals
#' and tests of close fit in the analysis of variance and contrast analysis.
#' Psychological Methods, 9, 164-182.
#'
#' @export
eta_squared <- function(
  model,
  partial = TRUE,
  generalized = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  alternative <- .match.alt(alternative, FALSE)
  out <- .anova_es(
    model,
    type = "eta",
    partial = partial,
    generalized = generalized,
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    ...
  )
  class(out) <- unique(c(
    "effectsize_anova",
    "effectsize_table",
    "see_effectsize_table",
    class(out)
  ))
  if ("CI" %in% colnames(out)) {
    attr(out, "ci_method") <- list(method = "ncp", distribution = "F")
  }
  attr(out, "approximate") <- isTRUE(attr(out, "approximate", exact = TRUE))
  .warn_type1(out, verbose)
  .warn_generalized_ci(out, verbose)
  return(out)
}

#' @rdname eta_squared
#' @export
omega_squared <- function(
  model,
  partial = TRUE,
  generalized = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  alternative <- .match.alt(alternative, FALSE)
  out <- .anova_es(
    model,
    type = "omega",
    partial = partial,
    generalized = generalized,
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    ...
  )
  class(out) <- unique(c(
    "effectsize_anova",
    "effectsize_table",
    "see_effectsize_table",
    class(out)
  ))
  if ("CI" %in% colnames(out)) {
    attr(out, "ci_method") <- list(method = "ncp", distribution = "F")
  }
  attr(out, "approximate") <- isTRUE(attr(out, "approximate", exact = TRUE))
  .warn_type1(out, verbose)
  .warn_generalized_ci(out, verbose)
  return(out)
}

#' @rdname eta_squared
#' @export
epsilon_squared <- function(
  model,
  partial = TRUE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  alternative <- .match.alt(alternative, FALSE)
  out <- .anova_es(
    model,
    type = "epsilon",
    partial = partial,
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    ...
  )
  class(out) <- unique(c(
    "effectsize_anova",
    "effectsize_table",
    "see_effectsize_table",
    class(out)
  ))
  if ("CI" %in% colnames(out)) {
    attr(out, "ci_method") <- list(method = "ncp", distribution = "F")
  }
  attr(out, "approximate") <- isTRUE(attr(out, "approximate", exact = TRUE))
  .warn_type1(out, verbose)
  return(out)
}

#' @rdname eta_squared
#' @inheritParams F_to_f
#' @param method What effect size should be used as the basis for Cohen's *f*?
#' @param model2 Optional second model for Cohen's f (/squared). If specified,
#'   returns the effect size for R-squared-change between the two models.
#' @export
cohens_f <- function(
  model,
  partial = TRUE,
  generalized = FALSE,
  squared = FALSE,
  method = c("eta", "omega", "epsilon"),
  model2 = NULL,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  alternative <- .match.alt(alternative, FALSE)
  if (!is.null(model2)) {
    return(.cohens_f_delta(
      model,
      model2,
      squared = squared,
      ci = ci,
      alternative = alternative,
      verbose = verbose
    ))
  }

  method <- match.arg(method)
  f <- switch(
    method,
    eta = eta_squared,
    omega = omega_squared,
    epsilon = epsilon_squared
  )

  res <- f(
    model,
    partial = partial,
    generalized = generalized,
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    ...
  )

  es_name <- get_effectsize_name(colnames(res))
  res[[es_name]] <- res[[es_name]] / (1 - res[[es_name]])
  if (grepl("_partial", es_name, fixed = TRUE)) {
    colnames(res)[colnames(res) == es_name] <- "Cohens_f2_partial"
  } else {
    colnames(res)[colnames(res) == es_name] <- "Cohens_f2"
  }

  if ("CI_low" %in% colnames(res)) {
    res$CI_low <- res$CI_low / (1 - res$CI_low)
    res$CI_high <- res$CI_high / (1 - res$CI_high)
  }

  if (!squared) {
    i <- colnames(res) %in%
      c("Cohens_f2", "Cohens_f2_partial", "CI_low", "CI_high")
    res[i] <- sqrt(res[i])
    colnames(res)[colnames(res) %in% c("Cohens_f2", "Cohens_f2_partial")] <-
      if ("Cohens_f2" %in% colnames(res)) "Cohens_f" else "Cohens_f_partial"
  }

  if ("CI" %in% colnames(res)) {
    attr(res, "ci_method") <- list(method = "ncp", distribution = "F")
  }
  class(res) <- unique(c(
    "effectsize_anova",
    "effectsize_table",
    "see_effectsize_table",
    class(res)
  ))
  attr(res, "approximate") <- isTRUE(attr(res, "approximate", exact = TRUE))
  attr(res, "table_footer") <- if (method != "eta") {
    sprintf(
      "Based on %s squared.",
      paste0(toupper(substring(method, 1, 1)), substring(method, 2))
    )
  }
  res
}

#' @rdname eta_squared
#' @export
cohens_f_squared <- function(
  model,
  partial = TRUE,
  generalized = FALSE,
  squared = TRUE,
  method = c("eta", "omega", "epsilon"),
  model2 = NULL,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
) {
  cohens_f(
    model,
    partial = partial,
    generalized = generalized,
    squared = squared,
    method = method,
    model2 = model2,
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    ...
  )
}


#' @keywords internal
.cohens_f_delta <- function(
  model,
  model2,
  squared = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE
) {
  # check
  if (
    !inherits(model, "lm") ||
      !inherits(model2, "lm") ||
      !insight::model_info(model)$is_linear ||
      !insight::model_info(model2)$is_linear
  ) {
    insight::format_error(
      "Cohen's f for R2-change only supported for fixed effect linear models."
    )
  }

  # Anova
  ANOVA <- stats::anova(model, model2)
  out <- F_to_f(
    ANOVA[2, "F"],
    abs(ANOVA[2, "Df"]),
    min(ANOVA["Res.Df"]),
    ci = ci,
    alternative = alternative,
    squared = squared
  )

  R2d <- performance::r2(model)[[1]] - performance::r2(model2)[[1]]
  out$R2_delta <- abs(R2d)

  return(out)
}

# Get ES ------------------------------------------------------------------

#' @param aov_table Input data frame
#' @param type Which effect size to compute?
#' @param include_intercept Should the intercept (`(Intercept)`) be included?
#' @param partial,generalized,ci,alternative,verbose See [eta_squared()].
#'
#' @rdname effectsize_API
#' @export
.es_aov_simple <- function(
  aov_table,
  type = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  include_intercept = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE
) {
  type <- match.arg(type)
  if (type == "epsilon") {
    # Generalized Epsilon Squared is not implemented.
    generalized <- FALSE
  }
  aov_table <- as.data.frame(aov_table)

  # Clean up data ---
  if (!"Mean_Square" %in% colnames(aov_table)) {
    aov_table[["Mean_Square"]] <- aov_table[["Sum_Squares"]] / aov_table[["df"]]
  }

  if (!"Residuals" %in% aov_table$Parameter) {
    insight::format_error(
      "No residuals data found - cannot compute effect size."
    )
  }

  # Include intercept? ---
  if (include_intercept) {
    if (verbose && !"(Intercept)" %in% aov_table$Parameter) {
      insight::format_warning(
        "Could not find Sum-of-Squares for the (Intercept) in the ANOVA table."
      )
    }
    values <- .values_aov(aov_table[aov_table$Parameter != "(Intercept)", ])
  } else {
    aov_table <- aov_table[aov_table$Parameter != "(Intercept)", ]
    values <- .values_aov(aov_table)
  }

  # Get error df ---
  df_error <- aov_table$df[aov_table$Parameter == "Residuals"]
  aov_table <- aov_table[aov_table$Parameter != "Residuals", , drop = FALSE]

  # Validate anova type (1,2,3) and partial ---
  anova_type <- NULL
  if (
    nrow(aov_table) == 1L &&
      (partial || isTRUE(generalized) || is.character(generalized))
  ) {
    if (verbose) {
      txt_type <- ifelse(
        isTRUE(generalized) || is.character(generalized),
        "generalized",
        "partial"
      )
      insight::format_alert(
        sprintf(
          "For one-way between subjects designs, %s %s squared is equivalent to %s squared. Returning %s squared.",
          txt_type,
          type,
          type,
          type
        )
      )
    }
    partial <- FALSE
    generalized <- FALSE
    anova_type <- NA
  }

  # Estimate effect size ---
  if (type == "eta") {
    # nolint
    if (isTRUE(generalized) || is.character(generalized)) {
      obs <- .observed_terms(aov_table$Parameter, generalized)
      obs_SSn1 <- sum(aov_table$Sum_Squares * obs)
      obs_SSn2 <- aov_table$Sum_Squares * obs

      aov_table$Eta2_generalized <- aov_table$Sum_Squares /
        (aov_table$Sum_Squares +
          values$Sum_Squares_residuals +
          obs_SSn1 -
          obs_SSn2)
    } else if (isTRUE(partial)) {
      aov_table$Eta2_partial <-
        aov_table$Sum_Squares /
        (aov_table$Sum_Squares + values$Sum_Squares_residuals)
    } else {
      aov_table$Eta2 <- aov_table$Sum_Squares / values$Sum_Squares_total
    }
  } else if (type == "omega") {
    if (isTRUE(generalized) || is.character(generalized)) {
      # between-subjects: every effect is tested against MS_error = MS_cells
      aov_table$Omega2_generalized <- .omega2_generalized(
        aov_table,
        MS_error = values$Mean_Square_residuals,
        obs = .observed_terms(aov_table$Parameter, generalized),
        N = values$n,
        MS_cells = values$Mean_Square_residuals
      )
    } else if (isTRUE(partial)) {
      aov_table$Omega2_partial <-
        (aov_table$Sum_Squares - aov_table$df * values$Mean_Square_residuals) /
        (aov_table$Sum_Squares +
          (values$n - aov_table$df) * values$Mean_Square_residuals)
      aov_table$Omega2_partial <- pmax(0, aov_table$Omega2_partial)
    } else {
      aov_table$Omega2 <-
        (aov_table$Sum_Squares - aov_table$df * values$Mean_Square_residuals) /
        (values$Sum_Squares_total + values$Mean_Square_residuals)
      aov_table$Omega2 <- pmax(0, aov_table$Omega2)
    }
  } else if (type == "epsilon") {
    if (isTRUE(partial)) {
      aov_table$Epsilon2_partial <-
        (aov_table$Sum_Squares - aov_table$df * values$Mean_Square_residuals) /
        (aov_table$Sum_Squares + values$Sum_Squares_residuals)
      aov_table$Epsilon2_partial <- pmax(0, aov_table$Epsilon2_partial)
    } else {
      aov_table$Epsilon2 <-
        (aov_table$Sum_Squares - aov_table$df * values$Mean_Square_residuals) /
        values$Sum_Squares_total
      aov_table$Epsilon2 <- pmax(0, aov_table$Epsilon2)
    }
  }

  out <- aov_table

  # Add CIs ---
  if (is.null(ci)) {
    alternative <- NULL
  } else if (isTRUE(generalized) || is.character(generalized)) {
    # The noncentrality of the F test does not determine generalized indices.
    out[c("CI", "CI_low", "CI_high")] <- list(ci, NA_real_, NA_real_)
    alternative <- NULL
  } else {
    # based on MBESS::ci.R2
    ES <- pmax(0, out[[ncol(out)]])
    f <- (ES / out$df) / ((1 - ES) / df_error)

    CI_tab <- # This really is a generic F_to_R2
      F_to_eta2(
        f,
        out$df,
        df_error,
        ci = ci,
        alternative = alternative,
        verbose = verbose
      )[-1]

    out[c("CI", "CI_low", "CI_high")] <- CI_tab[c("CI", "CI_low", "CI_high")]
  }

  # Clean up output ---
  out <- out[,
    colnames(out) %in%
      c(
        "Parameter",
        "Eta2",
        "Eta2_partial",
        "Eta2_generalized",
        "Omega2",
        "Omega2_partial",
        "Omega2_generalized",
        "Epsilon2",
        "Epsilon2_partial",
        if (!is.null(ci)) c("CI", "CI_low", "CI_high")
      ),
    drop = FALSE
  ]
  rownames(out) <- NULL
  out$Parameter <- as.character(out$Parameter)

  # Set attributes ---
  attr(out, "generalized") <- generalized
  attr(out, "ci") <- ci
  attr(out, "anova_type") <- anova_type
  attr(out, "approximate") <- FALSE
  attr(out, "alternative") <- alternative
  out
}

#' @param DV_names A character vector with the names of all the predictors,
#'   including the grouping variable (e.g., `"Subject"`).
#'
#' @rdname effectsize_API
#' @export
.es_aov_strata <- function(
  aov_table,
  DV_names,
  type = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  include_intercept = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE
) {
  type <- match.arg(type)
  if (type == "epsilon") {
    # Generalized Epsilon Squared is not implemented.
    generalized <- FALSE
  }
  aov_table <- as.data.frame(aov_table)

  # Clean up data ---
  if (!"Mean_Square" %in% colnames(aov_table)) {
    aov_table[["Mean_Square"]] <- aov_table[["Sum_Squares"]] / aov_table[["df"]]
  }

  if (!"Residuals" %in% aov_table$Parameter) {
    insight::format_error(
      "No residuals data found - cannot compute effect size."
    )
  }

  # Include intercept? ---
  if (include_intercept) {
    if (verbose && !"(Intercept)" %in% aov_table$Parameter) {
      insight::format_warning(
        "Could not find Sum-of-Squares for the (Intercept) in the ANOVA table."
      )
    }
    values <- .values_aov(
      aov_table[aov_table$Parameter != "(Intercept)", ],
      group = TRUE
    )
  } else {
    aov_table <- aov_table[aov_table$Parameter != "(Intercept)", ]
    values <- .values_aov(aov_table, group = TRUE)
  }

  # Get all the correct SSs... ---
  aov_table <- aov_table[aov_table$Parameter != "Residuals", , drop = FALSE]
  Sum_Squares_total <- sum(sapply(values, "[[", "Sum_Squares_total"))
  Sum_Squares_residuals <- sapply(
    values[aov_table$Group],
    "[[",
    "Sum_Squares_residuals"
  )
  Mean_Square_residuals <- sapply(
    values[aov_table$Group],
    "[[",
    "Mean_Square_residuals"
  )
  df_residuals <- sapply(values[aov_table$Group], "[[", "df_residuals")
  ns <- sapply(values[aov_table$Group], "[[", "n")

  # Estimate effect size ---
  if (type == "eta") {
    # nolint
    if (isTRUE(generalized) || is.character(generalized)) {
      obs <- .observed_terms(aov_table$Parameter, generalized)
      obs_SSn1 <- sum(aov_table$Sum_Squares * obs)
      obs_SSn2 <- aov_table$Sum_Squares * obs

      aov_table$Eta2_generalized <- aov_table$Sum_Squares /
        (aov_table$Sum_Squares +
          sum(sapply(values, "[[", "Sum_Squares_residuals")) +
          obs_SSn1 -
          obs_SSn2)
    } else if (isTRUE(partial)) {
      aov_table$Eta2_partial <-
        aov_table$Sum_Squares /
        (aov_table$Sum_Squares + Sum_Squares_residuals)
    } else {
      aov_table$Eta2 <- aov_table$Sum_Squares / Sum_Squares_total
    }
  } else if (type == "omega") {
    SSS_values <- values[[which(names(values) %in% DV_names)]]
    is_within <- !aov_table$Group %in% DV_names
    Sum_Squares_Subjects <- SSS_values$Sum_Squares_residuals
    Mean_Squares_Subjects <- SSS_values$Mean_Square_residuals

    if (isTRUE(generalized) || is.character(generalized)) {
      # Each effect is tested against the error term of its stratum. MS_cells
      # pools all error terms (subjects and subject-by-effect interactions).
      n_strata <- vapply(values, "[[", numeric(1), "n")
      SS_cells <- vapply(values, "[[", numeric(1), "Sum_Squares_residuals")
      df_cells <- vapply(values, "[[", numeric(1), "df_residuals")
      aov_table$Omega2_generalized <- .omega2_generalized(
        aov_table,
        MS_error = Mean_Square_residuals,
        obs = .observed_terms(aov_table$Parameter, generalized),
        N = sum(n_strata - 1) + 1,
        MS_cells = sum(SS_cells) / sum(df_cells)
      )
    } else if (isTRUE(partial)) {
      # implemented from https://www.jasonfinley.com/tools/OmegaSquaredQuickRef_JRF_3-31-13.pdf/
      aov_table$Omega2_partial <-
        (aov_table$Sum_Squares - aov_table$df * Mean_Square_residuals) /
        (aov_table$Sum_Squares +
          is_within * Sum_Squares_residuals +
          Sum_Squares_Subjects +
          Mean_Squares_Subjects)
      aov_table$Omega2_partial <- pmax(0, aov_table$Omega2_partial)
    } else {
      aov_table$Omega2 <-
        (aov_table$Sum_Squares - aov_table$df * Mean_Square_residuals) /
        (Sum_Squares_total + Mean_Squares_Subjects)
      aov_table$Omega2 <- pmax(0, aov_table$Omega2)
    }
  } else if (type == "epsilon") {
    if (isTRUE(partial)) {
      aov_table$Epsilon2_partial <-
        (aov_table$Sum_Squares - aov_table$df * Mean_Square_residuals) /
        (aov_table$Sum_Squares + Sum_Squares_residuals)
      aov_table$Epsilon2_partial <- pmax(0, aov_table$Epsilon2_partial)
    } else {
      aov_table$Epsilon2 <-
        (aov_table$Sum_Squares - aov_table$df * Mean_Square_residuals) /
        Sum_Squares_total
      aov_table$Epsilon2 <- pmax(0, aov_table$Epsilon2)
    }
  }

  out <- aov_table

  # Add CIs ---
  if (is.null(ci)) {
    alternative <- NULL
  } else if (isTRUE(generalized) || is.character(generalized)) {
    # The noncentrality of the F test does not determine generalized indices.
    out[c("CI", "CI_low", "CI_high")] <- list(ci, NA_real_, NA_real_)
    alternative <- NULL
  } else {
    # based on MBESS::ci.R2
    ES <- pmax(0, out[[ncol(out)]])
    f <- (ES / out$df) / ((1 - ES) / df_residuals)

    CI_tab <- # This really is a generic F_to_R2
      F_to_eta2(
        f,
        out$df,
        df_residuals,
        ci = ci,
        alternative = alternative,
        verbose = verbose
      )[-1]

    out[c("CI", "CI_low", "CI_high")] <- CI_tab[c("CI", "CI_low", "CI_high")]
  }

  # Clean up output ---
  out <- out[,
    colnames(out) %in%
      c(
        "Group",
        "Parameter",
        "Eta2",
        "Eta2_generalized",
        "Eta2_partial",
        "Omega2",
        "Omega2_partial",
        "Omega2_generalized",
        "Epsilon2",
        "Epsilon2_partial",
        if (!is.null(ci)) c("CI", "CI_low", "CI_high")
      ),
    drop = FALSE
  ]
  rownames(out) <- NULL
  out$Parameter <- as.character(out$Parameter)

  attr(out, "generalized") <- generalized
  attr(out, "ci") <- ci
  attr(out, "approximate") <- FALSE
  attr(out, "alternative") <- alternative
  out
}

#' @rdname effectsize_API
#' @export
.es_aov_table <- function(
  aov_table,
  type = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  include_intercept = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE
) {
  aov_table <- as.data.frame(aov_table)

  # Get correct function ---
  type <- match.arg(type)
  es_fun <- switch(
    type,
    eta = F_to_eta2,
    omega = F_to_omega2,
    epsilon = F_to_epsilon2
  )

  # Non-Partial / Generalized -> BAD ---
  if (verbose) {
    if (!isTRUE(partial)) {
      insight::format_warning(
        sprintf(
          "Currently only supports partial %s squared for this class of objects.",
          type
        )
      )
    }

    if (isTRUE(generalized) || is.character(generalized)) {
      insight::format_warning(
        sprintf(
          "Generalized %s squared is not supported for this class of object.",
          type
        )
      )
    }
  }

  # Turn ts to Fs (if needed) ---
  if (!"F" %in% colnames(aov_table)) {
    if ("t" %in% colnames(aov_table)) {
      aov_table[["F"]] <- aov_table[["t"]]^2
      aov_table[["df"]] <- 1
    } else {
      insight::format_error(
        "ANOVA table does not have F values - cannot compute effect size."
      )
    }
  }

  # include_intercept? ---
  if (include_intercept) {
    if (verbose && !"(Intercept)" %in% aov_table$Parameter) {
      insight::format_warning(
        "Could not find F statistic for the (Intercept) in the ANOVA table."
      )
    }
  } else {
    aov_table <- aov_table[aov_table$Parameter != "(Intercept)", , drop = FALSE]
  }

  ES_tab <- es_fun(
    aov_table[["F"]],
    aov_table[["df"]],
    aov_table[["df_error"]],
    ci = ci,
    alternative = alternative,
    verbose = verbose
  )

  out <- cbind(Parameter = aov_table[["Parameter"]], ES_tab)
  rownames(out) <- NULL
  out$Parameter <- as.character(out$Parameter)

  # Set attributes ---
  attr(out, "generalized") <- FALSE
  attr(out, "ci") <- if ("CI" %in% colnames(out)) ci
  attr(out, "alternative") <- if (!is.null(attr(out, "ci"))) alternative
  attr(out, "anova_type") <- NULL
  attr(out, "approximate") <- NULL
  out
}


# Default wrappers -------------------------------------------------------
# see eta_squared-methods.R for more

#' @keywords internal
.anova_es <-
  function(
    model,
    type = c("eta", "omega", "epsilon"),
    partial = TRUE,
    generalized = FALSE,
    ci = 0.95,
    alternative = "greater",
    verbose = TRUE,
    ...
  ) {
    UseMethod(".anova_es")
  }


#' @keywords internal
.anova_es.default <- function(model, ...) {
  .anova_es.anova(stats::anova(model), ...)
}

#' @keywords internal
.anova_es.anova <- function(
  model,
  type = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  include_intercept = FALSE,
  ...
) {
  F.nm <- c("F value", "approx F", "F-value", "F")
  df.nm <- c("NumDF", "num Df", "numDF", "npar", "Df")
  df_error.nm <- c("DenDF", "den Df", "denDF", "df_error", "Df.res")

  # If there is no df_error *or* if there IS a residuals row...
  if (!any(df_error.nm %in% colnames(model))) {
    # Pass to AOV method
    res <- .anova_es.aov(
      model,
      partial = partial,
      type = type,
      generalized = generalized,
      ci = ci,
      alternative = alternative,
      verbose = verbose,
      include_intercept = include_intercept,
      ...
    )
    return(res)
  }

  if (!any(F.nm %in% colnames(model)) || !any(df.nm %in% colnames(model))) {
    insight::format_error(
      "ANOVA table does not have F values or degrees of freedom,",
      "cannot compute effect size."
    )
  }

  Fi <- F.nm[F.nm %in% colnames(model)]
  dfi <- df.nm[df.nm %in% colnames(model)]
  df_errori <- df_error.nm[df_error.nm %in% colnames(model)]

  if (length(dfi) > 1L) {
    dfi <- dfi[1] # For MANOVA this should not use the MV-df
  }

  # Clean up table ---
  par_table <- data.frame(
    Parameter = rownames(model),
    F = model[, Fi],
    df = model[, dfi],
    df_error = model[, df_errori],
    stringsAsFactors = FALSE
  )
  par_table <- par_table[par_table[["Parameter"]] != "Residuals", ]

  out <-
    .es_aov_table(
      par_table,
      type = type,
      partial = partial,
      generalized = generalized,
      ci = ci,
      alternative = alternative,
      verbose = verbose,
      include_intercept = include_intercept
    )

  attr(out, "anova_type") <- tryCatch(
    attr(
      parameters::model_parameters(
        model,
        verbose = FALSE,
        es_type = NULL,
        include_intercept = include_intercept
      ),
      "anova_type"
    ),
    error = function(...) 1
  )
  attr(out, "approximate") <- TRUE
  out
}

#' @keywords internal
.anova_es.aov <- function(
  model,
  type = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  include_intercept = FALSE,
  ...
) {
  # if (!inherits(model, c("Gam", "anova"))) {
  #   # Pass to ANOVA table method
  #   res <- .anova_es.anova(
  #     stats::anova(model),
  #     type = type,
  #     partial = partial,
  #     generalized = generalized,
  #     ci = ci, alternative = alternative,
  #     verbose = verbose,
  #     ...
  #   )
  #   return(res)
  # }

  # TODO this should be in .anova_es.anvoa
  # TODO the aov method should convert to an anova table, then pass to anova
  params <- parameters::model_parameters(
    model,
    verbose = verbose,
    es_type = NULL,
    include_intercept = include_intercept
  )
  out <- .es_aov_simple(
    as.data.frame(params),
    type = type,
    partial = partial,
    generalized = generalized,
    ci = ci,
    alternative = alternative,
    verbose = verbose,
    include_intercept = include_intercept,
    ...
  )
  if (is.null(attr(out, "anova_type"))) {
    attr(out, "anova_type") <- attr(params, "anova_type")
  }
  out
}

#' @keywords internal
.anova_es.lm <- function(model, ...) {
  .anova_es.aov(stats::aov(model), ...)
}

.anova_es.glm <- .anova_es.lm

#' @keywords internal
.anova_es.aovlist <- function(
  model,
  type = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  include_intercept = FALSE,
  ...
) {
  params <- parameters::model_parameters(
    model,
    verbose = verbose,
    es_type = NULL,
    include_intercept = include_intercept
  )
  anova_type <- attr(params, "anova_type")
  params <- as.data.frame(params)

  DV_names <- insight::find_predictors(model)[[1]]

  out <-
    .es_aov_strata(
      params,
      DV_names = DV_names,
      type = type,
      partial = partial,
      generalized = generalized,
      ci = ci,
      alternative = alternative,
      verbose = verbose,
      include_intercept = include_intercept
    )
  attr(out, "anova_type") <- anova_type
  out
}


# Utils -------------------------------------------------------------------

#' @keywords internal
.omega2_generalized <- function(aov_table, MS_error, obs, N, MS_cells) {
  # Olejnik & Algina (2003), Eq. 7. SS_var / N estimates the variance of an
  # effect, and MS_cells estimates the variance of subjects and error.
  SS_var <- aov_table$Sum_Squares - aov_table$df * MS_error
  pmax(0, SS_var / (SS_var * (!obs) + sum(SS_var * obs) + N * MS_cells))
}

#' @keywords internal
.warn_generalized_ci <- function(out, verbose = TRUE) {
  generalized <- attr(out, "generalized", exact = TRUE)
  if (
    isTRUE(verbose) &&
      (isTRUE(generalized) || is.character(generalized)) &&
      "CI" %in% colnames(out)
  ) {
    insight::format_warning(
      "CIs are not available for generalized effect sizes; CI bounds are `NA`.",
      "See the section 'Generalized Eta and Omega Squared' in `?eta_squared`."
    )
  }
  invisible()
}

#' @keywords internal
.observed_terms <- function(terms, generalized) {
  # Which terms involve an observed variable? (adapted from afex)
  obs <- logical(length(terms))
  if (is.character(generalized)) {
    for (o in generalized) {
      oi <- grepl(paste0("\\b", o, "\\b"), terms)
      if (!any(oi)) {
        insight::format_error(sprintf("Observed variable not in data: %s", o))
      }
      obs <- obs | oi
    }
  }
  obs
}

#' @keywords internal
.values_aov <- function(params, group = FALSE) {
  # number of observations
  if (isTRUE(group)) {
    lapply(split(params, params$Group), function(.i) {
      N <- sum(.i$df) + 1
      .prepare_values_aov(.i, N)
    })
  } else {
    N <- sum(params$df) + 1
    .prepare_values_aov(params, N)
  }
}


#' @keywords internal
.prepare_values_aov <- function(params, N) {
  iResid <- params$Parameter == "Residuals"
  # get mean squared of residuals
  Mean_Square_residuals <- sum(params[iResid, "Mean_Square"])
  # get sum of squares of residuals
  Sum_Squares_residuals <- sum(params[iResid, "Sum_Squares"])
  # get total sum of squares
  Sum_Squares_total <- sum(params$Sum_Squares)
  # number of terms in model
  N_terms <- nrow(params) - 1
  # df residuals
  df_residuals <- sum(params[iResid, "df"])

  list(
    Mean_Square_residuals = Mean_Square_residuals,
    Sum_Squares_residuals = Sum_Squares_residuals,
    Sum_Squares_total = Sum_Squares_total,
    n_terms = N_terms,
    n = N,
    df_residuals = df_residuals
  )
}

#' @keywords internal
.warn_type1 <- function(out, verbose = TRUE) {
  anova_type <- attr(out, "anova_type", exact = TRUE)
  if (
    isTRUE(verbose) &&
      isTRUE(anova_type == 1) &&
      # Type does not matter with a single term, so we only warn for 2+ terms.
      sum(!out[["Parameter"]] %in% "(Intercept)") > 1L
  ) {
    insight::format_warning(
      paste(
        "Effect sizes are based on Type I (sequential) sums of squares,",
        "which depend on the order of the terms in the model."
      ),
      paste(
        "Consider Type II or III sums of squares,",
        "e.g., with `car::Anova()` or `afex::aov_car()`.",
        "See the section 'Type of Sums of Squares' in `?eta_squared`."
      )
    )
  }

  return(invisible())
}
