# Plot Integrated Brier Score Distribution Across Resampling Splits

Displays the distribution of IBS across cross-validation or bootstrap
splits.

## Usage

``` r
plot_tune_ibs_by_resample(data, label_map = NULL, style = NULL)
```

## Arguments

- data:

  A data frame from \[tune_alpha_by_split()\].

- label_map:

  Optional label mapping (see \[cbe_labels()\]).

- style:

  Optional label style (\`"short"\` or \`"full"\`).

## Value

A \`ggplot2\` object.

## Examples

``` r
df <- data.frame(
  inner_resamples_splits = rep(c("Fold1", "Fold2"), each = 2),
  alpha = c(0.2, 0.8, 0.2, 0.8),
  IBS = c(0.18, 0.17, 0.20, 0.19)
)
plot_tune_ibs_by_resample(df)
```
