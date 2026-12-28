# CBE ggplot2 Theme for Presentation Decks

Optimized for slides (PowerPoint/Keynote) with larger typography and
bottom legend.

## Usage

``` r
theme_cbe_deck(base_size = 14)
```

## Arguments

- base_size:

  Base font size (default: 14)

## Value

A ggplot2 theme object

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() +
  theme_cbe_deck()
```
