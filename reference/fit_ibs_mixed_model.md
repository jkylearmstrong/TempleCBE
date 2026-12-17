# Fit a Mixed-Effects Model for Integrated Brier Score Against Alpha

Fits a linear mixed-effects model (or fixed-effects regression fallback)
of Integrated Brier Score (IBS) or \`log10(IBS)\` against \`alpha\`,
accounting for grouping across resampling splits
(\`inner_resamples_splits\`). Returns the fitted model, tidy
coefficients, a formatted equation string, and model predictions along
the alpha spectrum.

## Usage

``` r
fit_ibs_mixed_model(data, log_ibs = TRUE)
```

## Arguments

- data:

  A data frame containing tuning results from \[tune_alpha_by_split()\].
  Must contain columns \`alpha\`, \`IBS\`, and
  \`inner_resamples_splits\`.

- log_ibs:

  Logical. When \`TRUE\` (default), models \`log10(IBS)\`. When
  \`FALSE\`, models raw \`IBS\`.

## Value

A list with class \`"cbe_tune_mixed_model"\` containing:

- model:

  The fitted \`merMod\` or \`lm\` model object

- equation:

  A character string with the fitted equation (e.g. \`"log10(IBS) =
  -0.8712 + 0.0450 \* alpha"\`)

- coefficients:

  A tibble with \`term\`, \`estimate\`, and standard error

- fitted:

  A tibble of predicted values across the alpha continuum

- data:

  The deduplicated per-split fit data used for modeling

## Details

This dynamic fitting eliminates hard-coded regression coefficients in
reports.

## Examples

``` r
df <- data.frame(
  inner_resamples_splits = rep(c("Fold1", "Fold2", "Fold3"), each = 3),
  alpha = rep(c(0.2, 0.5, 0.8), times = 3),
  IBS = c(0.18, 0.16, 0.17, 0.20, 0.19, 0.18, 0.17, 0.15, 0.16)
)
fit_ibs_mixed_model(df)
#> $model
#> Linear mixed model fit by REML ['lmerMod']
#> Formula: y ~ alpha + (1 | inner_resamples_splits)
#>    Data: df
#> REML criterion at convergence: -27.9347
#> Random effects:
#>  Groups                 Name        Std.Dev.
#>  inner_resamples_splits (Intercept) 0.03589 
#>  Residual                           0.02130 
#> Number of obs: 9, groups:  inner_resamples_splits, 3
#> Fixed Effects:
#> (Intercept)        alpha  
#>    -0.73580     -0.05384  
#> 
#> $equation
#> [1] "log10(IBS) = -0.7358 - 0.0538 * alpha"
#> 
#> $coefficients
#> # A tibble: 2 × 3
#>   term        estimate std_error
#>   <chr>          <dbl>     <dbl>
#> 1 (Intercept)  -0.736     0.0263
#> 2 alpha        -0.0538    0.0290
#> 
#> $fitted
#> # A tibble: 100 × 2
#>    alpha predicted
#>    <dbl>     <dbl>
#>  1 0.2      -0.747
#>  2 0.206    -0.747
#>  3 0.212    -0.747
#>  4 0.218    -0.748
#>  5 0.224    -0.748
#>  6 0.230    -0.748
#>  7 0.236    -0.749
#>  8 0.242    -0.749
#>  9 0.248    -0.749
#> 10 0.255    -0.750
#> # ℹ 90 more rows
#> 
#> $data
#> # A tibble: 9 × 4
#>   inner_resamples_splits alpha   IBS      y
#>   <chr>                  <dbl> <dbl>  <dbl>
#> 1 Fold1                    0.2  0.18 -0.745
#> 2 Fold1                    0.5  0.16 -0.796
#> 3 Fold1                    0.8  0.17 -0.770
#> 4 Fold2                    0.2  0.2  -0.699
#> 5 Fold2                    0.5  0.19 -0.721
#> 6 Fold2                    0.8  0.18 -0.745
#> 7 Fold3                    0.2  0.17 -0.770
#> 8 Fold3                    0.5  0.15 -0.824
#> 9 Fold3                    0.8  0.16 -0.796
#> 
#> attr(,"class")
#> [1] "cbe_tune_mixed_model" "list"                
```
