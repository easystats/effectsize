# Interpret Cohen's *q*

Interpretation of Cohen's *q*, the difference between two Fisher
*z*-transformed correlations, using rules of thumb.

## Usage

``` r
interpret_cohens_q(q, rules = "cohen1988", ...)
```

## Arguments

- q:

  Value or vector of effect size values.

- rules:

  Can be `"cohen1988"` (default) or a custom set of
  [`rules()`](https://easystats.github.io/effectsize/reference/rules.md).

- ...:

  Not directly used.

## Details

Cohen's *q* is the difference of two Fisher *z*-transformed
correlations, \\(q = \mathrm{atanh}(r_1) - \mathrm{atanh}(r_2)\\). The
transformation brings correlations to a scale on which differences have
an approximately constant sampling variance. Therefore, *q* is on the
scale of a standardized difference. The rule sets of
[`interpret_cohens_d()`](https://easystats.github.io/effectsize/reference/interpret_cohens_d.md)
(`"cohen1988"`, `"gignac2016"`, `"sawilowsky2009"` and `"lovakov2021"`)
can be applied to *q* with `interpret_cohens_d(q, rules = "...")`. Note
that the `"cohen1988"` rules of
[`interpret_cohens_d()`](https://easystats.github.io/effectsize/reference/interpret_cohens_d.md)
are the thresholds for *d* (0.2, 0.5, 0.8) and differ from the
thresholds for *q* used here.

## Rules

Rules apply to equally to positive and negative *q* (i.e., they are
given as absolute values).

- Cohen (1988) (`"cohen1988"`; default)

  - **q \< 0.1** - Very small

  - **0.1 \<= q \< 0.3** - Small

  - **0.3 \<= q \< 0.5** - Medium

  - **q \>= 0.5** - Large

## References

- Cohen, J. (1988). Statistical power analysis for the behavioral
  sciences (2nd Ed.). New York: Routledge.

## See also

[`interpret_cohens_d()`](https://easystats.github.io/effectsize/reference/interpret_cohens_d.md)

## Examples

``` r
interpret_cohens_q(0.05)
#> [1] "very small"
#> (Rules: cohen1988)
#> 
interpret_cohens_q(c(0.35, -0.6))
#> [1] "medium" "large" 
#> (Rules: cohen1988)
#> 

# q for the difference between r1 = 0.5 and r2 = 0.3
q <- atanh(0.5) - atanh(0.3)
interpret_cohens_q(q)
#> [1] "small"
#> (Rules: cohen1988)
#> 

# rules of interpret_cohens_d() applied to q
interpret_cohens_d(q, rules = "sawilowsky2009")
#> [1] "small"
#> (Rules: sawilowsky2009)
#> 
```
