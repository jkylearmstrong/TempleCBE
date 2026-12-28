# Format P-Values

Formats p-values with institutional threshold (\< 0.001).

## Usage

``` r
fmt_p(p)
```

## Arguments

- p:

  Numeric p-value

## Value

Formatted string (e.g., "p = 0.034" or "p \< 0.001")

## Examples

``` r
fmt_p(c(0.0002, 0.034, 0.45, NA))
#> [1] "p < 0.001" "p = 0.034" "p = 0.450" "—"        
```
