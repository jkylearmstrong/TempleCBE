# Univariable Kaplan-Meier and Cox Screening Engine

Pairs a univariable \[cox_single()\] Cox proportional hazards fit with
the matching Kaplan-Meier stratified survival curve for the same
predictor, so both are produced from a single call without refitting the
Cox model twice.

## Usage

``` r
km_single(data, outcome = "outcome", feature, conf_level = 0.95)
```

## Arguments

- data:

  A data frame containing survival data and the candidate feature.

- outcome:

  Character string naming the Surv object or outcome column in `data`
  (e.g., `"outcome"` or `"Surv(survival_time, status)"`).

- feature:

  Character string naming the candidate predictor column in `data`.
  Factor (or coercible) predictors are used directly as Kaplan-Meier
  strata; numeric predictors are binned into quartiles for the
  Kaplan-Meier strata (matching \[plot_cox_survival()\]'s convention),
  while the Cox side treats them as continuous.

- conf_level:

  Numeric confidence level (default: 0.95).

## Value

An object of class `cbe_km` containing:

- `cox`: The `cbe_cox` object from \[cox_single()\].

- `km_fit`: The
  [`survival::survfit`](https://rdrr.io/pkg/survival/man/survfit.html)
  object for the Kaplan-Meier curve.

- `km_tidy`:
  [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
  table of `km_fit`.

- `direction`: `"increases"` or `"decreases"`, pulled from the unrounded
  Cox hazard ratio (not the table's HR rounded to 2 decimals).

- `summary`: One-row-per-stratum tidy summary combining Cox hazard
  ratios and Kaplan-Meier median survival. For a numeric predictor the
  Cox side is a single continuous HR, labelled as such
  (\`HR_continuous\`); it is the same value on every stratum row, not a
  per-stratum HR.

- `feature`: Feature name string.

- `var_label`: Human-readable variable label.

## See also

\[cox_single()\], \[plot_cox_survival()\]

## Examples

``` r
df <- transform(survival::lung, outcome = survival::Surv(time, status))
km_single(df, feature = "age")
#> =======================================================
#> Kaplan-Meier & Cox PH Summary for: age (age)
#> =======================================================
#> 
#> The risk of the event increases with age.
#> 
#> Cox Coefficients:
#> # A tibble: 1 × 6
#>   Variable Level           Role         HR `95% CI`    p.value
#>   <chr>    <chr>           <chr>     <dbl> <chr>       <chr>  
#> 1 age      1-unit increase Covariate  1.02 1.00 – 1.04 0.042  
#> 
#> Kaplan-Meier Curve:
#> Call: survfit(formula = surv_fmla, data = strata_data)
#> 
#>                                     n events median 0.95LCL 0.95UCL
#> .cbe_km_strata_label=[39.0 – 56.0] 57     38    353     268     457
#> .cbe_km_strata_label=[56.0 – 63.0] 57     42    340     199     567
#> .cbe_km_strata_label=[63.0 – 69.0] 57     39    345     285     477
#> .cbe_km_strata_label=[69.0 – 82.0] 57     46    283     222     361
```
