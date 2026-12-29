# Extract standard errors / CIs from `effectsize` objects

See
[`parameters::standard_error()`](https://easystats.github.io/parameters/reference/standard_error.html)
and
[`parameters::ci()`](https://easystats.github.io/bayestestR/reference/ci.html)
for details.

## Usage

``` r
# S3 method for class 'effectsize_table'
standard_error(model, verbose = TRUE, ...)

# S3 method for class 'effectsize_table'
ci(x, verbose = TRUE, ...)
```

## Arguments

- model, x:

  An object returned by one of the effect size functions in this
  package.

- verbose:

  Toggle warnings and messages.

- ...:

  Arguments passed to or from other methods.

## Standard Errors

For some effect sizes that the SE is given on a transformed scale (e.g.,
for the odds-ratio the standard error is given for the *log*
odds-ratio). In these cases the name of the transformation is given as
`attr(, "transform")` and a warning is printed (unless
`verbose = FALSE`).

## Confidence Intervals

The method used to compute the confidence intervals is given as
`attr(, "ci_method")`.
