# Create an Interpretation Grid

Create a container for interpretation rules of thumb. Usually used in
conjunction with
[interpret](https://easystats.github.io/effectsize/reference/interpret.md).

## Usage

``` r
rules(values, labels = NULL, name = NULL, right = TRUE)

is.rules(x)

is.rules_list(x)

# S3 method for class 'rules'
transform(`_data`, transform = "identity", new_name = NULL, ...)

# S3 method for class 'rules'
c(...)
```

## Arguments

- values:

  Vector of reference values (edges defining categories or critical
  values).

- labels:

  Labels associated with each category. If `NULL`, will try to infer it
  from `values` (if it is a named vector or a list), otherwise, will
  return the breakpoints.

- name:

  Name of the set of rules (will be printed).

- right:

  logical, for threshold-type rules, indicating if the thresholds
  themselves should be included in the interval to the right (lower
  values) or in the interval to the left (higher values).

- x:

  An arbitrary R object.

- \_data:

  A set of `rules`.

- transform:

  Transformation to apply to the rules' values.

- new_name:

  Name to give to the new rule. Defaults to `transform(old_name)`

- ...:

  For [`transform()`](https://rdrr.io/r/base/transform.html), arguments
  passed to the `transform` function in
  [`transform()`](https://rdrr.io/r/base/transform.html). For `c(...)`,
  rules are combined. Otherwise ignored.

## See also

[`interpret()`](https://easystats.github.io/effectsize/reference/interpret.md)

## Examples

``` r
rules(c(0.2, 0.5, 0.8), c("small", "medium", "large"))
#> # Reference Values for Custom rules:
#> - 0.2 -> small
#> - 0.5 -> medium
#> - 0.8 -> large
rules(c("small" = 0.2, "medium" = 0.5), name = "Cohen's Rules")
#> # Reference Values for Cohen's Rules:
#> - 0.2 -> small
#> - 0.5 -> medium

(sig_rules <- rules(c(0.05), c("significant", "not significant"), right = FALSE))
#> # Reference Thresholds for Custom rules:
#> - x < 0.05 -> significant
#> - x >= 0.05 -> not significant

# Convert the rules for p-values to the rules for S-values
p_to_S <- function(p) -log2(p)
transform(sig_rules, p_to_S)
#> # Reference Thresholds for p_to_S(Custom rules):
#> - x < 4.3 -> significant
#> - x >= 4.3 -> not significant

```
