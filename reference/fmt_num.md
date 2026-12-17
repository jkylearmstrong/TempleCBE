# Format Numbers to Fixed Decimals

Format Numbers to Fixed Decimals

## Usage

``` r
fmt_num(x, digits = 2)
```

## Arguments

- x:

  Numeric value

- digits:

  Number of decimal places (default: 2)

## Value

Formatted character string

## Examples

``` r
fmt_num(c(1.2345, 10.5), digits = 2)
#> [1] "1.23"  "10.50"
```
