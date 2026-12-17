# Missing Data Audit Plot

Generates dodged percentage bar charts comparing data completeness
across modalities.

## Usage

``` r
plot_missingness(data, base_size = 13)
```

## Arguments

- data:

  Data frame with columns: `parameter`, `pct` (fraction missing),
  `method`.

- base_size:

  Base font size (default: 13).

## Value

A ggplot2 object.

## Examples

``` r
df <- data.frame(
  parameter = c("pH", "pH", "Lactate", "Lactate"),
  pct = c(0.05, 0.12, 0.08, 0.20),
  method = c("OSM3/Spin", "ABL", "OSM3/Spin", "ABL")
)
plot_missingness(df)
```
