#' Deprecated / Defunct Functions
#'
#'
#' @aliases probs_to_odds.data.frame
#' @aliases odds_to_probs.data.frame
#' @aliases print_html.rules
#'
#' @rdname effectsize_deprecated
#' @name effectsize_deprecated
NULL

# December 2026 -----------------------------------------------------

#' @export
print_html.rules <- function(x, ...) {
  .Deprecated("print_md(<rules>)", old = "print_html(<rules>)")
}


# July 2025 ---------------------------------------------------------------

#' @keywords internal
.deprecated_df_methods <- function(funname) {
  insight::format_error(
    sprintf("%s(<data.frame>) is deprecated.", funname),
    "You can use:",
    sprintf("datawizard::data_modify(data, .at = ..., .modify = %s)", funname),
    "Or",
    sprintf("dplyr::mutate(data, dplyr::across(..., %s))", funname),
    "Instead."
  )
}

#' @keywords internal
.Deprecated_arg <- function(call, old, new = NULL, msg = NULL) {
  if (!old %in% names(call)) {
    if (is.null(new)) {
      return(invisible())
    }
    return(call[[new]])
  }

  msg_ <- sprintf("'%s' argument has been deprecated.", old)
  if (!is.null(new)) {
    msg_ <- c(msg_, sprintf("Use '%s' argument instead.", new))
  }
  insight::format_warning(c(msg_, msg))
  return(call[[old]])
}
