# Temple University CBE ggplot2 Themes, Palettes, and Formatters

Consistent institutional branding and clean publication/presentation
styling for Temple University Center for Biostatistics & Epidemiology.

A minimal, publication-ready ggplot2 theme with clean gridlines and bold
strip text.

## Usage

``` r
theme_cbe(base_size = 11, base_family = "")
```

## Arguments

- base_size:

  Base font size (default: 11)

- base_family:

  Base font family (default: "")

## Value

A ggplot2 theme object

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() +
  theme_cbe()
```
