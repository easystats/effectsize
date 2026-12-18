#' Interpret Correlation Coefficient
#'
#' @param r Value or vector of correlation coefficient.
#' @param rules Can be `"funder2019"` (default), `"gignac2016"`, `"cohen1988"`,
#'   `"evans1996"`, `"lovakov2021"` or a custom set of [rules()].
#' @param ... Not directly used.
#'
#' @details
#' Since Cohen's _w_ does not have a fixed upper bound, for all by the most
#' simple of cases (2-by-2 or 1-by-2 tables), interpreting Cohen's _w_ as a
#' correlation coefficient is inappropriate (Ben-Shachar, et al., 2024; Cohen,
#' 1988, p. 222). Please us [cramers_v()] of the like instead.
#'
#'
#' @note As \eqn{\phi}{\phi} can be larger than 1 - it is recommended to compute
#'   and interpret Cramer's *V* instead.
#'
#' @section Rules:
#'
#' Rules apply to positive and negative *r* alike.
#'
#' ```{r, echo=FALSE, results = "asis"}
#' print_md(.rules_r, value_name = "r")
#' ```
#'
#' @examples
#' interpret_r(.015)
#' interpret_r(c(.5, -.02))
#' interpret_r(.3, rules = "lovakov2021")
#' @seealso Page 88 of APA's 6th Edition.
#'
#' @references
#' - Lovakov, A., & Agadullina, E. R. (2021). Empirically Derived Guidelines for
#' Effect Size Interpretation in Social Psychology. European Journal of Social
#' Psychology.
#'
#' - Funder, D. C., & Ozer, D. J. (2019). Evaluating effect size in
#' psychological research: sense and nonsense. Advances in Methods and Practices
#' in Psychological Science.
#'
#' - Gignac, G. E., & Szodorai, E. T. (2016). Effect size guidelines for
#' individual differences researchers. Personality and individual differences,
#' 102, 74-78.
#'
#' - Cohen, J. (1988). Statistical power analysis for the behavioral sciences
#' (2nd Ed.). New York: Routledge.
#'
#' - Evans, J. D. (1996). Straightforward statistics for the behavioral
#' sciences. Thomson Brooks/Cole Publishing Co.
#'
#' - Ben-Shachar, M.S., Patil, I., Thériault, R., Wiernik, B.M., Lüdecke, D.
#' (2023). Phi, Fei, Fo, Fum: Effect Sizes for Categorical Data That Use the
#' Chi‑Squared Statistic. Mathematics, 11, 1982. \doi{10.3390/math11091982}
#'
#' @keywords interpreters
#' @export
interpret_r <- function(r, rules = "funder2019", ...) {
  rules <- .match.rules(rules, .rules_r)

  interpret(r, rules, transform = abs)
}

#' @export
#' @rdname interpret_r
interpret_phi <- interpret_r

#' @export
#' @rdname interpret_r
interpret_cramers_v <- interpret_r

#' @export
#' @rdname interpret_r
interpret_rank_biserial <- interpret_r

#' @export
#' @rdname interpret_r
interpret_fei <- interpret_r

#' @keywords internal
.rules_r <- c(
  funder2019 = rules(
    c(0.05, 0.1, 0.2, 0.3, 0.4),
    c("tiny", "very small", "small", "medium", "large", "very large"),
    right = FALSE
  ),
  gignac2016 = rules(
    c(0.1, 0.2, 0.3),
    c("very small", "small", "moderate", "large"),
    right = FALSE
  ),
  cohen1988 = rules(
    c(0.1, 0.3, 0.5),
    c("very small", "small", "moderate", "large"),
    right = FALSE
  ),
  evans1996 = rules(
    c(0.2, 0.4, 0.6, 0.8),
    c("very weak", "weak", "moderate", "strong", "very strong"),
    right = FALSE
  ),
  lovakov2021 = rules(
    c(0.12, 0.24, 0.41),
    c("very small", "small", "medium", "large"),
    right = FALSE
  )
)
