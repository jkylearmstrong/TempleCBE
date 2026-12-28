# Ridgeline Density Comparison of Original vs Imputed Distributions

Displays overlapping density ridgelines comparing observed versus
imputed distributions.

## Usage

``` r
plot_imputed_ridgeline(orig, imp, cols)
```

## Arguments

- orig:

  Data frame containing original (pre-imputation) values.

- imp:

  Data frame containing post-imputation values.

- cols:

  Character vector of variable names to compare.

## Value

A \`ggplot2\` object.

## Examples

``` r
orig <- data.frame(x = c(1.2, NA, 3.4, NA, 2.1, 4.0))
imp  <- data.frame(x = c(1.2, 2.5, 3.4, 2.8, 2.1, 4.0))
plot_imputed_ridgeline(orig, imp, cols = "x")
#> Picking joint bandwidth of 0.47
```
