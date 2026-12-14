#' @rdname t_to_r
#' @export
t_to_d <- function(
  t,
  df_error,
  paired = FALSE,
  n1 = NULL,
  n2 = NULL,
  ci = 0.95,
  alternative = "two.sided",
  verbose = TRUE,
  ...
) {
  alternative <- .match.alt(alternative)
  if (!is.null(n1) || !is.null(n2)) {
    if (is.null(n1) || is.null(n2)) {
      insight::format_error("Both `n1` and `n2` must be provided.")
    }
    if (paired) {
      insight::format_error(
        "`n1` and `n2` cannot be used with `paired = TRUE`."
      )
    }
    if (
      !is.numeric(n1) ||
        !is.numeric(n2) ||
        anyNA(c(n1, n2)) ||
        any(c(n1, n2) <= 0)
    ) {
      insight::format_error("`n1` and `n2` must be positive numbers.")
    }
    # d = t * sqrt(1 / n1 + 1 / n2), scaled from the t statistic
    d_scale <- sqrt(1 / n1 + 1 / n2)
    if (missing(df_error)) {
      if (verbose) {
        insight::format_warning(
          "`df_error` was not provided, and will be calculated from `n1` and `n2`."
        )
      }
      df_error <- n1 + n2 - 2
    }
  } else {
    # Will be 1 if TRUE, and 2 if FALSE
    d_scale <- (2 - paired) / sqrt(df_error)
  }

  res <- data.frame(d = as.vector(d_scale * t))

  if (.test_ci(ci)) {
    res$CI <- ci
    ci.level <- .adjust_ci(ci, alternative)

    ts <- t(mapply(
      .get_ncp_t,
      as.vector(t),
      as.vector(df_error),
      ci.level
    ))

    res$CI_low <- as.vector(d_scale * ts[, 1])
    res$CI_high <- as.vector(d_scale * ts[, 2])

    ci_method <- list(method = "ncp", distribution = "t")
    res <- .limit_ci(res, alternative, -Inf, Inf)
  } else {
    ci_method <- alternative <- NULL
  }

  class(res) <- c("effectsize_table", "see_effectsize_table", class(res))
  attr(res, "ci") <- ci
  attr(res, "ci_method") <- ci_method
  attr(res, "alternative") <- alternative
  return(res)
}


# z -----------------------------------------------------------------------

#' @rdname t_to_r
#' @export
z_to_d <- function(
  z,
  n,
  paired = FALSE,
  ci = 0.95,
  alternative = "two.sided",
  ...
) {
  alternative <- .match.alt(alternative)

  # Will be 1 if TRUE, and 2 if FALSE
  paired <- 2 - paired

  res <- data.frame(d = as.vector(paired * z / sqrt(n)))

  if (.test_ci(ci)) {
    res$CI <- ci
    ci.level <- .adjust_ci(ci, alternative)

    alpha <- 1 - ci.level
    probs <- c(alpha / 2, 1 - alpha / 2)

    qs <- stats::qnorm(probs)
    zs <- cbind(qs[1] + z, qs[2] + z)

    res$CI_low <- as.vector(paired * zs[, 1] / sqrt(n))
    res$CI_high <- as.vector(paired * zs[, 2] / sqrt(n))

    ci_method <- list(method = "normal")
    res <- .limit_ci(res, alternative, -Inf, Inf)
  } else {
    ci_method <- alternative <- NULL
  }

  class(res) <- c("effectsize_table", "see_effectsize_table", class(res))
  attr(res, "ci") <- ci
  attr(res, "ci_method") <- ci_method
  attr(res, "alternative") <- alternative
  return(res)
}


# F -----------------------------------------------------------------------

#' @rdname t_to_r
#' @export
F_to_d <- function(
  f,
  df,
  df_error,
  paired = FALSE,
  ci = 0.95,
  alternative = "two.sided",
  ...
) {
  if (df > 1) {
    insight::format_error(
      "Cannot convert F with more than 1 df to (partial) r."
    )
  }
  t_to_d(
    sqrt(f),
    df_error,
    paired = paired,
    ci = ci,
    alternative = alternative,
    ...
  )
}
