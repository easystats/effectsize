#' Extract standard errors / CIs from `effectsize` objects
#'
#' See [parameters::standard_error()] and [parameters::ci()] for details.
#'
#' @param model An object returned by one of the effect size functions in this package.
#' @inheritParams parameters::standard_error
#'
#' @importFrom parameters standard_error
#' @importFrom bayestestR ci
#'
#' @export
standard_error.effectsize_table <- function(model, verbose = TRUE, ...) {
  se <- attr(model, "SE", exact = TRUE)

  if (is.null(se)) {
    if (isTRUE(verbose)) {
      insight::format_warning(
        "Could not extract standard errors of standardized coefficients."
      )
    }
    return(NULL)
  }

  if ("Term" %in% colnames(model)) {
    colnames(model)[colnames(model) == "Term"] <- "Parameter"
  }
  if ("Parameter" %in% colnames(model)) {
    model$SE <- se
    model <- model[,
      !is_effectsize_name(colnames(model)) & !grepl("^CI", colnames(model)),
      drop = FALSE
    ]
    as.data.frame(model)
  } else {
    data.frame(Parameter = colnames(model)[1], SE = se)
  }
}

#' @export
#' @rdname standard_error.effectsize_table
ci.effectsize_table <- function(model, verbose = TRUE, ...) {
  if (!"CI_low" %in% colnames(model)) {
    if (verbose) {
      insight::format_warning(
        "Could not extract confidence intervals from model object."
      )
    }

    return(NULL)
  }

  if ("Term" %in% colnames(model)) {
    colnames(model)[colnames(model) == "Term"] <- "Parameter"
  }
  if (!"Parameter" %in% colnames(model)) {
    model <- cbind(Parameter = colnames(model)[1], model)
  }
  model <- model[, !is_effectsize_name(colnames(model)), drop = FALSE]
  as.data.frame(model)
}
