# Effect Size for Rank Based ANOVA

Compute rank epsilon squared (\\(E^2_R\\)) or rank eta squared
(\\(\eta^2_H\\)) (to accompany
[`stats::kruskal.test()`](https://rdrr.io/r/stats/kruskal.test.html)),
and Kendall's *W* (to accompany
[`stats::friedman.test()`](https://rdrr.io/r/stats/friedman.test.html))
effect sizes for non-parametric (rank sum) one-way ANOVAs.

## Usage

``` r
rank_epsilon_squared(
  x,
  groups,
  data = NULL,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
)

rank_eta_squared(
  x,
  groups,
  data = NULL,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
)

kendalls_w(
  x,
  groups,
  blocks,
  data = NULL,
  blocks_on_rows = TRUE,
  ci = 0.95,
  alternative = "greater",
  verbose = TRUE,
  ...
)
```

## Arguments

- x:

  Can be one of:

  - A numeric or ordered vector, or a character name of one in `data`.

  - A list of vectors (for `rank_eta/epsilon_squared()`).

  - A matrix of `blocks x groups` (for `kendalls_w()`) (or
    `groups x blocks` if `blocks_on_rows = FALSE`). See details for the
    `blocks` and `groups` terminology used here.

  - A formula in the form of:

    - `DV ~ groups` for `rank_eta/epsilon_squared()`.

    - `DV ~ groups | blocks` for `kendalls_w()` (See details for the
      `blocks` and `groups` terminology used here).

- groups, blocks:

  A factor vector giving the group / block for the corresponding
  elements of `x`, or a character name of one in `data`. Ignored if `x`
  is not a vector.

- data:

  An optional data frame containing the variables.

- ci:

  Confidence Interval (CI) level

- alternative:

  Confidence interval type. `"greater"` (the default) computes a
  one-sided lower bound, `"less"` computes a one-sided upper bound, and
  `"two.sided"` computes both bounds.

- verbose:

  Toggle warnings and messages on or off.

- ...:

  Arguments passed to or from other methods. When `x` is a formula,
  these can be `subset` and `na.action`.

- blocks_on_rows:

  Are blocks on rows (`TRUE`) or columns (`FALSE`).

## Value

A data frame with the effect size and its CI.

## Details

The rank epsilon squared and rank eta squared are appropriate for
non-parametric tests of differences between 2 or more samples (a rank
based ANOVA). See
[stats::kruskal.test](https://rdrr.io/r/stats/kruskal.test.html). Values
range from 0 to 1, with larger values indicating larger differences
between groups.\
\
Kendall's *W* is appropriate for non-parametric tests of differences
between 2 or more dependent samples (a rank based rmANOVA), where each
`group` (e.g., experimental condition) was measured for each `block`
(e.g., subject). This measure is also common as a measure of reliability
of the rankings of the `groups` between raters (`blocks`). See
[stats::friedman.test](https://rdrr.io/r/stats/friedman.test.html).
Values range from 0 to 1, with larger values indicating larger
differences between groups / higher agreement between raters.

## Confidence (Compatibility) Intervals (CIs)

Confidence intervals use noncentral distributions.

- For \\(E^2_R\\) and \\(\eta^2_H\\), the Kruskal-Wallis statistic
  \\(H\\) is treated as noncentral chi-squared with \\(k - 1\\) degrees
  of freedom (\\(k\\) groups).

- For Kendall's *W* (\\(n\\) groups, \\(m\\) blocks), \\(F = (m - 1) W /
  (1 - W)\\) is treated as noncentral *F* with \\(df_1 = n - 1 - 2/m\\)
  and \\(df_2 = (m - 1) df_1\\) degrees of freedom (with ties, the
  tie-corrected *W* is used).

A [simulation](https://github.com/easystats/effectsize/pull/754)
compared the coverage of these intervals with the bootstrap which was
originally implamented in this function. They were found to be more
accurate and faster, except for two-sided intervals for Kendall's *W* in
some conditions (heavy-tailed errors, large *W*, few blocks) where the
upper limit was often too low. For these conditions, a warning is issued
(set `verbose = FALSE` to suppress).

Unless stated otherwise, confidence (compatibility) intervals (CIs) are
estimated using the noncentrality parameter method (also called the
"pivot method"). This method finds the noncentrality parameter ("*ncp*")
of a noncentral *t*, *F*, or \\(\chi^2\\) distribution that places the
observed *t*, *F*, or \\(\chi^2\\) test statistic at the desired
probability point of the distribution. For example, if the observed *t*
statistic is 2.0, with 50 degrees of freedom, for which cumulative
noncentral *t* distribution is *t* = 2.0 the .025 quantile (answer: the
noncentral *t* distribution with *ncp* = .04)? After estimating these
confidence bounds on the *ncp*, they are converted into the effect size
metric to obtain a confidence interval for the effect size (Steiger,
2004).\
\
For additional details on estimation and troubleshooting, see
[effectsize_CIs](https://easystats.github.io/effectsize/reference/effectsize_CIs.md).

## Ties and Zeros

When tied values occur, they are each given the average of the ranks
that would have been given had no ties occurred. This results in an
effect size of reduced magnitude. A correction has been applied for
Kendall's *W*.

For the one sample and paired samples cases in
[`rank_biserial()`](https://easystats.github.io/effectsize/reference/rank_biserial.md),
zero differences are discarded by default. With `zeros = "pratt"` they
are retained in the ranking and count toward the maximal rank sum
(Pratt, 1959). See examples.

## CIs and Significance Tests

"Confidence intervals on measures of effect size convey all the
information in a hypothesis test, and more." (Steiger, 2004). Confidence
(compatibility) intervals and p values are complementary summaries of
parameter uncertainty given the observed data. A dichotomous hypothesis
test could be performed with either a CI or a p value. The 100 (1 -
\\(\alpha\\))% confidence interval contains all of the parameter values
for which *p* \> \\(\alpha\\) for the current data and model. For
example, a 95% confidence interval contains all of the values for which
p \> .05.\
\
Note that a confidence interval including 0 *does not* indicate that the
null (no effect) is true. Rather, it suggests that the observed data
together with the model and its assumptions combined do not provided
clear evidence against a parameter value of 0 (same as with any other
value in the interval), with the level of this evidence defined by the
chosen \\(\alpha\\) level (Rafi & Greenland, 2020; Schweder & Hjort,
2016; Xie & Singh, 2013). To infer no effect, additional judgments about
what parameter values are "close enough" to 0 to be negligible are
needed ("equivalence testing"; Bauer & Kiesser, 1996).

## Plotting with `see`

The `see` package contains relevant plotting functions. See the
[plotting vignette in the `see`
package](https://easystats.github.io/see/articles/effectsize.html).

## References

- Kendall, M.G. (1948) Rank correlation methods. London: Griffin.

- Tomczak, M., & Tomczak, E. (2014). The need to report effect size
  estimates revisited. An overview of some recommended measures of
  effect size. Trends in sport sciences, 1(21), 19-25.

## See also

Other rank-based effect sizes:
[`p_superiority()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
[`rank_biserial()`](https://easystats.github.io/effectsize/reference/rank_biserial.md)

Other effect sizes for ANOVAs:
[`eta_squared()`](https://easystats.github.io/effectsize/reference/eta_squared.md),
[`rmsse()`](https://easystats.github.io/effectsize/reference/rmsse.md)

## Examples

``` r
# \donttest{
# Rank Eta/Epsilon Squared
# ========================

rank_eta_squared(mpg ~ cyl, data = mtcars)
#> Eta2 (rank) |       95% CI
#> --------------------------
#> 0.82        | [0.38, 1.00]
#> 
#> - One-sided CIs: upper bound fixed at [1.00].

rank_epsilon_squared(mpg ~ cyl, data = mtcars)
#> Epsilon2 (rank) |       95% CI
#> ------------------------------
#> 0.83            | [0.35, 1.00]
#> 
#> - One-sided CIs: upper bound fixed at [1.00].


# Kendall's W
# ===========
dat <- data.frame(
  cond = c("A", "B", "A", "B", "A", "B"),
  ID = c("L", "L", "M", "M", "H", "H"),
  y = c(44.56, 28.22, 24, 28.78, 24.56, 18.78)
)
(W <- kendalls_w(y ~ cond | ID, data = dat, verbose = FALSE))
#> Kendall's W |       95% CI
#> --------------------------
#> 0.11        | [0.00, 1.00]
#> 
#> - One-sided CIs: upper bound fixed at [1.00].

interpret_kendalls_w(0.11)
#> [1] "slight agreement"
#> (Rules: landis1977)
#> 
interpret(W, rules = "landis1977")
#> Kendall's W |       95% CI |   Interpretation
#> ---------------------------------------------
#> 0.11        | [0.00, 1.00] | slight agreement
#> 
#> - One-sided CIs: upper bound fixed at [1.00].
#> - Interpretation rule: landis1977
# }
```
