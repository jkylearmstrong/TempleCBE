# Summary Table of Coefficient Stability Across Tuning Resamples

Calculates selection frequency and distribution of coefficient estimates
for each feature across resamples.

## Usage

``` r
tbl_tune_coef(data, label_map = NULL, style = NULL)
```

## Arguments

- data:

  A data frame from \[tune_alpha_by_split()\].

- label_map:

  Optional label mapping (see \[cbe_labels()\]).

- style:

  Optional label style (\`"short"\` or \`"full"\`).

## Value

A tibble of feature coefficient stability statistics.

## Details

\`prop_selected\` is \`n_selected\` divided by the number of fits of the
term (distinct resampling-split by \`alpha\` combinations when \`data\`
identifies them with a column \`inner_resamples_splits\`,
\`inner_resamples\` or \`split\`; without such a column it is the share
of the fits of each term with a non-zero estimate, and a message says
so). Dividing by the number of splits alone would overstate the
proportion whenever several alphas are tuned per split.

## Examples

``` r
df <- data.frame(
  inner_resamples_splits = rep(c("Fold1", "Fold2"), each = 2),
  term = rep(c("age", "bmi"), each = 2),
  estimate = c(0.04, 0.05, -0.12, -0.10)
)
tbl_tune_coef(df)
#> # A tibble: 2 × 8
#>   term  n_selected prop_selected mean_estimate sd_estimate median_estimate
#>   <chr>      <int>         <dbl>         <dbl>       <dbl>           <dbl>
#> 1 age            2             2         0.045     0.00707           0.045
#> 2 bmi            2             2        -0.11      0.0141           -0.11 
#> # ℹ 2 more variables: q25 <dbl>, q75 <dbl>
```
