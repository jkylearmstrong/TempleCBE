# Format a Percentage

Format a Percentage

## Usage

``` r
fmt_pct(x, digits = 1)
```

## Arguments

- x:

  Numeric proportion between 0 and 1

- digits:

  Number of decimal places (default: 1)

## Value

Formatted character string with '%'

## Examples

``` r
fmt_pct(c(0.123, 0.5, 0.995))
#> [1] "12.3%" "50.0%" "99.5%"
```
