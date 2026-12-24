# Discrete Color Scale for Temple CBE

Discrete Color Scale for Temple CBE

## Usage

``` r
scale_color_cbe(...)
```

## Arguments

- ...:

  Arguments passed to
  [`ggplot2::scale_color_manual`](https://ggplot2.tidyverse.org/reference/scale_manual.html)

## Value

A \`ggplot2\` discrete color scale object.

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, color = factor(cyl))) +
  ggplot2::geom_point() +
  scale_color_cbe()
```
