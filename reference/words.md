# Combine Character Vector into Natural-Language Words

Combine Character Vector into Natural-Language Words

## Usage

``` r
words(x, none = "none")
```

## Arguments

- x:

  Character vector

- none:

  Fallback text when vector is empty (default: "none")

## Value

Character string (e.g., "A, B, and C")

## Examples

``` r
words(c("A", "B", "C"))
#> [1] "A, B, and C"
words(character())
#> [1] "none"
```
