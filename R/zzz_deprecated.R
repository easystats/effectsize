#' Deprecated / Defunct Functions
#'
#' The data frame methods of [odds_to_probs()] and [probs_to_odds()] were
#' removed in July 2025. Use `datawizard::data_modify()` or `dplyr::mutate()`
#' to convert columns of a data frame.
#'
#' @aliases probs_to_odds.data.frame
#' @aliases odds_to_probs.data.frame
#'
#' @rdname effectsize_deprecated
#' @name effectsize_deprecated
NULL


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
