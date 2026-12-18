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
