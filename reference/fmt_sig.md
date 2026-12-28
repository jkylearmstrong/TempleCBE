# Format Significant Figures

Format Significant Figures

## Usage

``` r
fmt_sig(x, digits = 3)
```

## Arguments

- x:

  Numeric value

- digits:

  Number of significant figures (default: 3)

## Value

Formatted character string

## Examples

``` r
fmt_sig(c(0.001234, 123.45), digits = 3)
#> [1] "0.00123" "123"    
```
