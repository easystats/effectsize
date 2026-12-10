#' @export
print.rules <- function(x, digits = "signif2", ...) {
  x_fmt <- format(x, digits = digits, ...)

  if (length(x$values) == length(x$labels)) {
    cat(insight::export_table(
      x_fmt,
      align = "rl",
      format = NULL,
      sep = " ~ ",
      ...
    ))
  } else {
    cat(insight::export_table(
      x_fmt,
      align = "rcl",
      format = NULL,
      sep = " ",
      ...
    ))
  }
  invisible(x)
}


#' @export
print_md.rules <- function(
  x,
  value_name = "x",
  rule_name = "`{.rn}`:",
  digits = "signif2",
  ...
) {
  # Rules with thresholds are printed as a markdown list. `value_name` is the
  # name of the value in the conditions. `{.rn}` in `rule_name` is replaced by
  # the name of the rules.
  if (length(x$values) == length(x$labels)) {
    x_fmt <- format(x, digits = digits, output = "markdown", ...)
    return(insight::export_table(x_fmt, align = "rl", format = "markdown", ...))
  }

  V <- insight::format_value(x$values, digits = digits)
  L <- x$labels
  L <- paste0(toupper(substr(L, 1, 1)), substring(L, 2))
  n <- length(V)

  if (isTRUE(attr(x, "right"))) {
    lt_lower <- "<"
    lt_upper <- "<="
  } else {
    lt_lower <- "<="
    lt_upper <- "<"
  }

  conditions <- c(
    paste(value_name, lt_upper, V[1]),
    if (n > 1L) paste(V[-n], lt_lower, value_name, lt_upper, V[-1]),
    paste(V[n], lt_lower, value_name)
  )

  insight::check_if_installed("knitr")
  header <- gsub("{.rn}", attr(x, "rule_name"), rule_name, fixed = TRUE)
  knitr::asis_output(
    paste(c("", header, paste0("- **", conditions, "** - ", L), ""), collapse = "\n")
  )
}


#' @export
print_html.rules <- function(x, digits = "signif2", ...) {
  x_fmt <- format(x, digits = digits, output = "html", ...)

  if (length(x$values) == length(x$labels)) {
    insight::export_table(x_fmt, align = "rl", format = "html", ...)
  } else {
    insight::export_table(x_fmt, align = "rcl", format = "html", ...)
  }
}


#' @export
format.rules <- function(x, digits = "signif2", output = "text", ...) {
  name <- attr(x, "rule_name")

  V <- insight::format_value(x$values, digits = digits, ...)
  V <- insight::format_value(V, width = max(nchar(V)), ...)
  L <- x$labels

  if (length(V) == length(L)) {
    title_type <- "Values"

    out <- data.frame(
      Labels = L,
      Values = V
    )
  } else {
    title_type <- "Thresholds"

    if (isTRUE(attr(x, "right"))) {
      gLeft <- " <"
      gRight <- "<= "
    } else {
      gLeft <- " <="
      gRight <- "< "
    }

    out <- data.frame(
      Lower = paste0(c("", V), c("", rep(gLeft, length(V)))),
      Label = L,
      Upper = paste0(c(rep(gRight, length(V)), ""), c(V, "")),
      check.names = FALSE
    )
  }

  if (output == "text") {
    if (length(L) != length(V)) {
      colnames(out)[c(1, 3)] <- " "
    }
    caption <- c(
      sprintf("# Reference %s (%s)", title_type, name),
      .pcl["interpret"]
    )
  } else {
    caption <- sprintf("Reference %s (%s)", title_type, name)
  }

  attr(out, "table_caption") <- caption

  out
}


#' @export
print.effectsize_interpret <- function(x, ...) {
  orig_x <- x

  name <- attr(attr(x, "rules"), "rule_name")
  attr(x, "rules") <- NULL

  class(x) <- class(x)[-1]
  print(x, ...)

  insight::print_color(paste0("(Rules: ", name, ")\n"), .pcl["interpret"])

  invisible(orig_x)
}
