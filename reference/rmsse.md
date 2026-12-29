# Root-Mean-Square Standardized Effect (RMSSE)

Compute the root-mean-square standardized effect (RMSSE; Steiger, 2004)
for the differences between the means of several groups, with a
confidence interval based on the noncentral *F* distribution.

## Usage

``` r
rmsse(model, ci = 0.95, alternative = "greater", verbose = TRUE, ...)

# S3 method for class 'lm'
rmsse(model, ci = 0.95, alternative = "greater", verbose = TRUE, type = 1, ...)
```

## Arguments

- model:

  A linear model without random effects (`lm` or `aov`), or the result
  of [`stats::oneway.test()`](https://rdrr.io/r/stats/oneway.test.html).

- ci:

  Confidence Interval (CI) level

- alternative:

  a character string specifying the alternative hypothesis; Controls the
  type of CI returned: `"greater"` (default) or `"less"` (one-sided CI),
  or `"two.sided"` (two-sided CI). Partial matching is allowed (e.g.,
  `"g"`, `"l"`, `"two"`...). See *One-Sided CIs* in
  [effectsize_CIs](https://easystats.github.io/effectsize/reference/effectsize_CIs.md).

- verbose:

  Toggle warnings and messages on or off.

- ...:

  Arguments passed to or from other methods.

- type:

  Type of the sums of squares: `1` (the default), `2`, or `3`. Types 2
  and 3 require the **car** package. See *Type of Sums of Squares* in
  [`eta_squared()`](https://easystats.github.io/effectsize/reference/eta_squared.md).

## Value

A data frame with the effect size (`RMSSE`) and its confidence interval
(`CI_low` and `CI_high`), one row per model term.

## Details

For an effect with `df` numerator degrees of freedom in a
between-subjects design, the RMSSE is

\$\$\psi = \sqrt{\frac{\lambda}{n\_\psi \\, df}}\$\$

where \\(\lambda\\) is the noncentrality parameter of the *F* statistic
(the observed noncentrality \\(\hat{\lambda} = df \cdot F\\)) and
\\(n\_\psi = N / cells\\) (Steiger, 2004, Equation 18). For a one-way
design with *k* groups of equal size, \\(\psi\\) is the square root of
the sum of the squared standardized deviations of the group means from
the grand mean, divided by \\(k - 1\\).

`rmsse()` counts the combinations of factor levels that are observed in
the data. Empty cells are not counted. For nested terms such as `A/B`,
the count is therefore the same whether the labels of `B` are reused
within each level of `A` or are unique.

Note that terms that involve numeric predictors return `NA`.

### Unequal Cell Sizes

\\(N / cells\\) is the average cell size. In a one-way design with
unequal group sizes, each squared deviation is weighted by the size of
its group, as in Cohen's *f*. In unbalanced factorial designs, the
result depends on the `type` of the sums of squares.

## Confidence (Compatibility) Intervals (CIs)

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

## References

- Steiger, J. H. (2004). Beyond the F test: Effect size confidence
  intervals and tests of close fit in the analysis of variance and
  contrast analysis. Psychological Methods, 9(2), 164-182.
  [doi:10.1037/1082-989X.9.2.164](https://doi.org/10.1037/1082-989X.9.2.164)

## See also

[`F_to_rmsse()`](https://easystats.github.io/effectsize/reference/F_to_eta2.md)

Other effect sizes for ANOVAs:
[`eta_squared()`](https://easystats.github.io/effectsize/reference/eta_squared.md),
[`rank_epsilon_squared()`](https://easystats.github.io/effectsize/reference/rank_epsilon_squared.md)

## Examples

``` r
data("mtcars")
mtcars$cyl <- factor(mtcars$cyl)
mtcars$am <- factor(mtcars$am)

rmsse(aov(mpg ~ cyl, data = mtcars))
#> # Effect Size for ANOVA (Type I)
#> 
#> Parameter | RMSSE |      95% CI
#> -------------------------------
#> cyl       |  1.93 | [1.36, Inf]
#> 
#> - One-sided CIs: upper bound fixed at [Inf].

rmsse(oneway.test(mpg ~ cyl, data = mtcars, var.equal = TRUE))
#> RMSSE |      95% CI
#> -------------------
#> 1.93  | [1.36, Inf]
#> 
#> - One-sided CIs: upper bound fixed at [Inf].

model <- lm(mpg ~ cyl * am, data = mtcars)
rmsse(model, type = 2)
#> # Effect Size for ANOVA (Type II)
#> 
#> Parameter | RMSSE |      95% CI
#> -------------------------------
#> cyl       |  1.53 | [1.00, Inf]
#> am        |  0.50 | [0.00, Inf]
#> cyl:am    |  0.51 | [0.00, Inf]
#> 
#> - One-sided CIs: upper bound fixed at [Inf].
```
