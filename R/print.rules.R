# rules --------------------------------------

#' @export
print.rules <- function(x, ...) {
  x_fmt <- format(x, output = "text", ...)

  insight::print_color(
    sprintf("# %s for %s\n", x_fmt[1], x_fmt[2]),
    .pcl["title"]
  )
  cat(x_fmt[-(1:2)], sep = "\n")

  invisible(x)
}


#' @export
print_md.rules <- function(x, ...) {
  x_fmt <- format(x, output = "md", ...)

  cat(sprintf("%s for _%s_\n", x_fmt[1], x_fmt[2]))
  cat(x_fmt[-(1:2)], sep = "\n")
}

#' @export
print_html.rules <- function(x, ...) {
  x_fmt <- format(x, output = "html", ...)

  cat(sprintf("%s for <i>%s</i>\n", x_fmt[1], x_fmt[2]))
  cat(x_fmt[-(1:2)], sep = "\n")
}

#' @export
format.rules <- function(
  x,
  output = c("text", "md", "html"),
  digits = "signif2",
  value_name = "x",
  ...
) {
  output <- match.arg(output)
  name <- attr(x, "rule_name")

  V <- insight::format_value(x$values, digits = digits, ...)
  # V <- insight::format_value(V, width = max(nchar(V)), ...)
  L <- switch(
    output,
    text = insight::color_text(x$labels, "bold"),
    md = paste0("**", x$labels, "**"),
    html = paste0("<b>", x$labels, "</b>")
  )

  arrow <- if (output != "text" || getOption("es.use_symbols", FALSE)) {
    "\u2192"
  } else {
    "->"
  }

  if (.rule_type(x) == "values") {
    title_type <- "Reference Values"
    out <- sprintf("- %s %s %s", V, arrow, L)
  } else {
    title_type <- "Reference Thresholds"

    n <- length(V)
    is_right <- isTRUE(attr(x, "right"))

    # First:
    out_first <- if (is_right) {
      sprintf("- %s <= %s %s %s", value_name, V[1], arrow, L[1])
    } else {
      sprintf("- %s < %s %s %s", value_name, V[1], arrow, L[1])
    }

    # Last:
    out_last <- if (is_right) {
      sprintf("- %s > %s %s %s", value_name, V[n], arrow, L[n + 1])
    } else {
      sprintf("- %s >= %s %s %s", value_name, V[n], arrow, L[n + 1])
    }

    # Rest:
    out_rest <- if (n > 2) {
      V_right <- V[1:(n - 1)]
      V_left <- V[2:n]
      L_rest <- L[2:n]

      if (is_right) {
        sprintf(
          "- %s < %s <= %s %s %s",
          V_right,
          value_name,
          V_left,
          arrow,
          L_rest
        )
      } else {
        sprintf(
          "- %s <= %s < %s %s %s",
          V_right,
          value_name,
          V_left,
          arrow,
          L_rest
        )
      }
    }

    out <- c(out_first, out_rest, out_last)
  }

  c(
    title_type,
    sprintf("%s:", name),
    out
  )
}


# rules_list ---------------------------------------------------

#' @export
print.rules_list <- function(x, ...) {
  x_fmt <- format(x, output = "text", ...)

  if (isTRUE(attr(x, "mixed"))) {
    cat(insight::print_color(
      "# Mixed Reference Type:\n",
      .pcl["title"]
    ))
  } else {
    cat(insight::print_color(
      sprintf("# %s:\n", x_fmt[[1]][1]),
      .pcl["title"]
    ))
  }

  x_fmt <- lapply(x_fmt, function(x) {
    x <- utils::tail(x, -1)
    x[1] <- sprintf("- %s", x[1])
    x[-1] <- sprintf("   %s", x[-1])
    x
  })
  cat(unlist(x_fmt), sep = "\n")
  invisible(x)
}

#' @export
print_md.rules_list <- function(x, ...) {
  x_fmt <- format(x, output = "md", ...)

  if (isTRUE(attr(x, "mixed"))) {
    cat("Mixed Reference Type:\n")
  } else {
    cat(sprintf("%s:\n", x_fmt[[1]][1]))
  }

  x_fmt <- lapply(x_fmt, function(x) {
    x <- utils::tail(x, -1)
    x[1] <- sprintf("- %s", x[1])
    x[-1] <- sprintf("   %s", x[-1])
    x
  })
  cat(unlist(x_fmt), sep = "\n")
  invisible(x)
}

#' @export
print_html.rules_list <- function(x, ...) {
  x_fmt <- format(x, output = "html", ...)

  if (isTRUE(attr(x, "mixed"))) {
    cat("Mixed Reference Type:\n")
  } else {
    cat(sprintf("%s:\n", x_fmt[[1]][1]))
  }

  x_fmt <- lapply(x_fmt, function(x) {
    x <- utils::tail(x, -1)
    x[1] <- sprintf("- %s", x[1])
    x[-1] <- sprintf("   %s", x[-1])
    x
  })
  cat(unlist(x_fmt), sep = "\n")
  invisible(x)
}

#' @export
format.rules_list <- function(x, ...) {
  lapply(x, format, ...)
}

# effectsize_interpret -----------------------------------------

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
