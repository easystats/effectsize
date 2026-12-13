# rules --------------------------------------

#' @export
print.rules <- function(x, ...) {
  x_fmt <- format(x, ...)

  insight::print_color(
    sprintf("# %s for %s\n", x_fmt[1], x_fmt[2]),
    .pcl["interpret"]
  )
  cat(x_fmt[-(1:2)], sep = "\n")

  invisible(x)
}


#' @export
print_md.rules <- function(x, ...) {
  x_fmt <- format(x, ...)

  cat(sprintf("%s for _%s_\n", x_fmt[1], x_fmt[2]))
  cat(x_fmt[-(1:2)], sep = "\n")
}

#' @export
format.rules <- function(
  x,
  digits = "signif2",
  value_name = "x",
  ...
) {
  name <- attr(x, "rule_name")

  V <- insight::format_value(x$values, digits = digits, ...)
  # V <- insight::format_value(V, width = max(nchar(V)), ...)
  L <- x$labels

  if (length(V) == length(L)) {
    title_type <- "Reference Values"
    out <- sprintf("- %s -> %s", V, L)
  } else {
    title_type <- "Reference Thresholds"

    if (isTRUE(attr(x, "right"))) {
      gLeft <- " <"
      gRight <- "<= "
      last <- "> "
    } else {
      gLeft <- " <="
      gRight <- "< "
      last <- ">= "
    }

    out <- sprintf(
      "- %s %s %s -> %s",
      paste0(
        c("", utils::head(V, -1), ""),
        c("", rep(gLeft, length(V) - 1), "")
      ),
      value_name,
      paste0(
        c(rep(gRight, length(V)), last),
        c(V, utils::tail(V, 1))
      ),
      L
    )
  }

  c(
    title_type,
    sprintf("%s:", name),
    gsub("\\s+", " ", out, useBytes = TRUE)
  )
}


# rules_list ---------------------------------------------------

#' @export
print.rules_list <- function(x, ...) {
  x_fmt <- format(x, ...)

  cat(insight::print_color(
    sprintf("# %s:\n", x_fmt[[1]][1]),
    .pcl["interpret"]
  ))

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
  x_fmt <- format(x, ...)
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
