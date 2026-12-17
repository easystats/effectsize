#' Extract standard errors / CIs from `effectsize` objects
#'
#' See [parameters::standard_error()] and [parameters::ci()] for details.
#'
#' @param model,x An object returned by one of the effect size functions in this package.
#' @inheritParams parameters::standard_error
#' @inheritParams bayestestR::ci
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
ci.effectsize_table <- function(x, verbose = TRUE, ...) {
  if (!"CI_low" %in% colnames(x)) {
    if (verbose) {
      insight::format_warning(
        "Could not extract confidence intervals from model object."
      )
    }

    return(NULL)
  }

  if ("Term" %in% colnames(x)) {
    colnames(x)[colnames(x) == "Term"] <- "Parameter"
  }
  if (!"Parameter" %in% colnames(x)) {
    x <- cbind(Parameter = colnames(x)[1], x)
  }
  x <- x[, !is_effectsize_name(colnames(x)), drop = FALSE]
  as.data.frame(x)
}
