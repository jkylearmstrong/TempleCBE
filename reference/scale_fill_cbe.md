# Discrete Fill Scale for Temple CBE

Discrete Fill Scale for Temple CBE

## Usage

``` r
scale_fill_cbe(...)
```

## Arguments

- ...:

  Arguments passed to
  [`ggplot2::scale_fill_manual`](https://ggplot2.tidyverse.org/reference/scale_manual.html)

## Value

A \`ggplot2\` discrete fill scale object.

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), fill = factor(cyl))) +
  ggplot2::geom_bar() +
  scale_fill_cbe()
```
