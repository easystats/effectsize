# Dominance Effect Sizes for Rank Based Differences

Compute the rank-biserial correlation (\\(r\_{rb}\\)) and Cliff's
*delta* (\\(\delta\\)) effect sizes for non-parametric (rank sum)
differences. These effect sizes of dominance are closely related to the
[Common Language Effect
Sizes](https://easystats.github.io/effectsize/reference/p_superiority.md).
Pair with any reported
[`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html).

## Usage

``` r
rank_biserial(
  x,
  y = NULL,
  data = NULL,
  mu = 0,
  paired = FALSE,
  reference = NULL,
  ci = 0.95,
  alternative = "two.sided",
  verbose = TRUE,
  ...,
  zeros = c("drop", "pratt")
)

cliffs_delta(
  x,
  y = NULL,
  data = NULL,
  mu = 0,
  reference = NULL,
  ci = 0.95,
  alternative = "two.sided",
  verbose = TRUE,
  ...
)
```

## Arguments

- x, y:

  A numeric or ordered vector, or a character name of one in `data`. Any
  missing values (`NA`s) are dropped from the resulting vector. `x` can
  also be a formula (see
  [`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html)),
  in which case `y` is ignored.

- data:

  An optional data frame containing the variables.

- mu:

  a number indicating the value around which (a-)symmetry (for
  one-sample or paired samples) or shift (for independent samples) is to
  be estimated. See
  [stats::wilcox.test](https://rdrr.io/r/stats/wilcox.test.html).

- paired:

  If `TRUE`, the values of `x` and `y` are considered as paired. This
  produces an effect size that is equivalent to the one-sample effect
  size on `x - y`.

- reference:

  (Optional) character value of the "group" used as the reference. By
  default, the *second* group is the reference group.

- ci:

  Confidence Interval (CI) level

- alternative:

  a character string specifying the alternative hypothesis; Controls the
  type of CI returned: `"two.sided"` (default, two-sided CI),
  `"greater"` or `"less"` (one-sided CI). Partial matching is allowed
  (e.g., `"g"`, `"l"`, `"two"`...). See *One-Sided CIs* in
  [effectsize_CIs](https://easystats.github.io/effectsize/reference/effectsize_CIs.md).

- verbose:

  Toggle warnings and messages on or off.

- ...:

  Arguments passed to or from other methods. When `x` is a formula,
  these can be `subset` and `na.action`.

- zeros:

  How to treat zero differences (`(x - y) - mu == 0`) in the one sample
  and paired samples cases. `"drop"` (default) discards them before
  ranking, as
  [`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html)
  does (Wilcoxon, 1945). `"pratt"` keeps them in the ranking and then
  gives them no signed rank (Pratt, 1959). This lowers the magnitude of
  the effect size when zero differences occur.

## Value

A data frame with the effect size `r_rank_biserial` and its CI (`CI_low`
and `CI_high`).

## Details

The rank-biserial correlation is appropriate for non-parametric tests of
differences - both for the one sample or paired samples case, that would
normally be tested with Wilcoxon's Signed Rank Test (giving the
**matched-pairs** rank-biserial correlation) and for two independent
samples case, that would normally be tested with Mann-Whitney's *U* Test
(giving **Glass'** rank-biserial correlation). See
[stats::wilcox.test](https://rdrr.io/r/stats/wilcox.test.html). In both
cases, the correlation represents the difference between the proportion
of favorable and unfavorable pairs / signed ranks (Kerby, 2014). Values
range from `-1` complete dominance of the second sample (*all* values of
the second sample are larger than *all* the values of the first sample)
to `+1` complete dominance of the fist sample (*all* values of the
second sample are smaller than *all* the values of the first sample).\
\
Cliff's *delta* is an alias to the rank-biserial correlation in the two
sample case.

## Ties and Zeros

When tied values occur, they are each given the average of the ranks
that would have been given had no ties occurred. This results in an
effect size of reduced magnitude. A correction has been applied for
Kendall's *W*.

For the one sample and paired samples cases in `rank_biserial()`, zero
differences are discarded by default. With `zeros = "pratt"` they are
retained in the ranking and count toward the maximal rank sum (Pratt,
1959). See examples.

## Confidence (Compatibility) Intervals (CIs)

Confidence intervals are computed on Fisher's *z* scale, `atanh(r)`, and
back-transformed with
[`tanh()`](https://rdrr.io/r/base/Hyperbolic.html). (`WIP/rb_coverage/`
in the package sources provides a simulation study of for the coverage
of these methods.)

For **two independent samples**, the variance of the \\(\hat{p}\\) ([the
probability of
superiority](https://easystats.github.io/effectsize/reference/p_superiority.md))
is the Brunner-Munzel placement variance (Brunner & Munzel, 2000;
Neubert & Brunner, 2007). The interval uses the delta method for
Fisher's *z* and a *t* quantile with the Brunner-Munzel (Satterthwaite)
degrees of freedom. If the variance estimate is zero (complete
separation of the samples, or all values tied), the score interval of
Newcombe (2006, method 5) is returned.

For **one sample and paired samples**, the variance is the jackknife
variance of the U-statistic (Hoeffding, 1948; Lee, 1990). The interval
uses a *t* quantile with `n - 1` degrees of freedom. If the variance
estimate is zero (or `n = 2`), a Wilson score interval is returned. The
sample size `n` is respects `zeros = "drop"` or `zeros = "pratt"` (see
above).

The Common Language Effect Sizes that are transformations of the
rank-biserial correlation (`p_superiority(parametric = FALSE)`,
[`vd_a()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
[`wmw_odds()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
see
[`rb_to_p_superiority()`](https://easystats.github.io/effectsize/reference/diff_to_cles.md))
inherit these intervals. The non-parametric
[`cohens_u1()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
[`cohens_u2()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
[`cohens_u3()`](https://easystats.github.io/effectsize/reference/p_superiority.md)
and
[`p_overlap()`](https://easystats.github.io/effectsize/reference/p_superiority.md)
use the bootstrap.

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

- Cureton, E. E. (1956). Rank-biserial correlation. Psychometrika,
  21(3), 287-290.

- Glass, G. V. (1965). A ranking variable analogue of biserial
  correlation: Implications for short-cut item analysis. Journal of
  Educational Measurement, 2(1), 91-95.

- Kerby, D. S. (2014). The simple difference formula: An approach to
  teaching nonparametric correlation. Comprehensive Psychology, 3,
  11-IT.

- King, B. M., & Minium, E. W. (2008). Statistical reasoning in the
  behavioral sciences. John Wiley & Sons Inc.

- Cliff, N. (1993). Dominance statistics: Ordinal analyses to answer
  ordinal questions. Psychological bulletin, 114(3), 494.

- Brunner, E., & Munzel, U. (2000). The nonparametric Behrens-Fisher
  problem: Asymptotic theory and a small-sample approximation.
  Biometrical Journal, 42(1), 17-25.

- Neubert, K., & Brunner, E. (2007). A studentized permutation test for
  the non-parametric Behrens-Fisher problem. Computational Statistics &
  Data Analysis, 51(10), 5192-5204.

- Newcombe, R. G. (2006). Confidence intervals for an effect size
  measure based on the Mann-Whitney statistic. Part 2: Asymptotic
  methods and evaluation. Statistics in Medicine, 25(4), 559-573.

- Hoeffding, W. (1948). A class of statistics with asymptotically normal
  distribution. Annals of Mathematical Statistics, 19(3), 293-325.

- Lee, A. J. (1990). U-statistics: Theory and practice. Marcel Dekker.

- Pratt, J. W. (1959). Remarks on zeros and ties in the Wilcoxon signed
  rank procedures. Journal of the American Statistical Association,
  54(287), 655-667.
  [doi:10.1080/01621459.1959.10501526](https://doi.org/10.1080/01621459.1959.10501526)

- Wilcoxon, F. (1945). Individual comparisons by ranking methods.
  Biometrics Bulletin, 1(6), 80-83.

- Tomczak, M., & Tomczak, E. (2014). The need to report effect size
  estimates revisited. An overview of some recommended measures of
  effect size.

## See also

Other standardized differences:
[`cohens_d()`](https://easystats.github.io/effectsize/reference/cohens_d.md),
[`mahalanobis_d()`](https://easystats.github.io/effectsize/reference/mahalanobis_d.md),
[`means_ratio()`](https://easystats.github.io/effectsize/reference/means_ratio.md),
[`p_superiority()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
[`repeated_measures_d()`](https://easystats.github.io/effectsize/reference/repeated_measures_d.md)

Other rank-based effect sizes:
[`p_superiority()`](https://easystats.github.io/effectsize/reference/p_superiority.md),
[`rank_epsilon_squared()`](https://easystats.github.io/effectsize/reference/rank_epsilon_squared.md)

## Examples

``` r
# \donttest{
data(mtcars)
mtcars$am <- factor(mtcars$am)
mtcars$cyl <- factor(mtcars$cyl)

# Two Independent Samples ----------
(rb <- rank_biserial(mpg ~ am, data = mtcars))
#> r (rank biserial) |         95% CI
#> ----------------------------------
#> -0.66             | [-0.88, -0.22]
# Same as:
# rank_biserial("mpg", "am", data = mtcars)
# rank_biserial(mtcars$mpg[mtcars$am=="0"], mtcars$mpg[mtcars$am=="1"])
# cliffs_delta(mpg ~ am, data = mtcars)

# More options:
rank_biserial(mpg ~ am, data = mtcars, mu = -5)
#> r (rank biserial) |        95% CI
#> ---------------------------------
#> -0.21             | [-0.61, 0.27]
#> 
#> - Deviation from a difference of -5.
print(rb, append_CLES = TRUE)
#> r (rank biserial) |         95% CI
#> ----------------------------------
#> -0.66             | [-0.88, -0.22]
#> 
#> 
#> ## Common Language Effect Sizes:
#> Pr(superiority) |       95% CI
#> ------------------------------
#> 0.17            | [0.06, 0.39]
#> 
#> - Non-parametric CLES


# One Sample ----------
# Adapted from help("wilcox.test")
x <- c(1.83, 0.50, 1.62, 2.48, 1.68, 1.88, 1.55, 1.30, 3.06)
y <- c(0.878, 0.647, 0.598, 2.05, 1.06, 1.29, 1.06, 1.29, 3.06) # last observation didn't change
depression <- data.frame(first = x, second = y, change = y - x)

rank_biserial(change ~ 1, data = depression)
#> r (rank biserial) |         95% CI
#> ----------------------------------
#> -0.89             | [-0.99, -0.19]

# same as:
# rank_biserial("change", data = depression)
# rank_biserial(depression$change)

# More options:
rank_biserial(change ~ 1, data = depression, mu = -0.5)
#> r (rank biserial) |        95% CI
#> ---------------------------------
#> 0.11              | [-0.73, 0.82]
#> 
#> - Deviation from a difference of -0.5.
rank_biserial(change ~ 1, data = depression, zeros = "pratt") # keeps zeros
#> r (rank biserial) |         95% CI
#> ----------------------------------
#> -0.84             | [-0.98, -0.12]


# Paired Samples ----------
(rb <- rank_biserial(Pair(first, second) ~ 1, data = depression))
#> r (rank biserial) |       95% CI
#> --------------------------------
#> 0.89              | [0.19, 0.99]

# same as:
# rank_biserial(depression$first, depression$second, paired = TRUE)

interpret_rank_biserial(0.78)
#> [1] "very large"
#> (Rules: funder2019)
#> 
interpret(rb, rules = "funder2019")
#> r (rank biserial) |       95% CI | Interpretation
#> -------------------------------------------------
#> 0.89              | [0.19, 0.99] |     very large
#> 
#> - Interpretation rule: funder2019
# }
```
