#' Interpret Cohen's *q*
#'
#' @param q Value or vector of effect size values.
#' @param rules Can be `"cohen1988"` (default) or a custom set of [rules()].
#' @param ... Not directly used.
#'
#' @section Rules:
#'
#' Rules apply to equally to positive and negative *q* (i.e., they are given as
#' absolute values).
#'
#' - Cohen (1988) (`"cohen1988"`; default)
#'   - **q < 0.1** - Very small
#'   - **0.1 <= q < 0.3** - Small
#'   - **0.3 <= q < 0.5** - Medium
#'   - **q >= 0.5** - Large
#'
#' @examples
#' interpret_cohens_q(0.05)
#' interpret_cohens_q(c(0.35, -0.6))
#'
#' @references
#' - Cohen, J. (1988). Statistical power analysis for the behavioral sciences
#' (2nd Ed.). New York: Routledge.
#'
#' @seealso [cohens_q()]
#' @keywords interpreters
#' @export
interpret_cohens_q <- function(q, rules = "cohen1988", ...) {
  rules <- .match.rules(
    rules,
    list(
      cohen1988 = rules(
        c(0.1, 0.3, 0.5),
        c("very small", "small", "medium", "large"),
        name = "cohen1988",
        right = FALSE
      )
    )
  )

  interpret(q, rules, transform = abs)
}
