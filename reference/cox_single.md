# Univariable Cox Proportional Hazards Screening Engine

Fits a univariable Cox proportional hazards model, validates the
proportional hazards assumption, formats coefficients with explicit
reference levels, generates plain-language clinical interpretations, and
gathers model fit metrics.

## Usage

``` r
cox_single(data, outcome = "outcome", feature, conf_level = 0.95, ...)
```

## Arguments

- data:

  A data frame containing survival data and the candidate feature.

- outcome:

  Character string naming the Surv object or outcome column in `data`
  (e.g., `"outcome"` or `"Surv(survival_time, status)"`).

- feature:

  Character string naming the candidate predictor column in `data`.

- conf_level:

  Numeric confidence level (default: 0.95).

- ...:

  Additional arguments passed to
  [`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html)
  (e.g., `weights`, `ties`).

## Value

An object of class `cbe_cox` containing:

- `model`: The fitted
  [`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html)
  object.

- `zph`: The
  [`survival::cox.zph`](https://rdrr.io/pkg/survival/man/cox.zph.html)
  proportional hazards test object.

- `zph_table`: Formatted assumption test table.

- `zph_violated`: Logical indicating whether the assumption was violated
  (p \< 0.05).

- `zph_text`: Automated sentence summarizing the assumption test.

- `table`: Clean coefficient table with explicit reference level rows
  for factors.

- `interpretation`: Plain-language automated interpretation of the
  hazard ratio(s).

- `glance`: One-row data frame of model goodness-of-fit metrics.

- `feature`: Feature name string.

- `var_label`: Human-readable variable label.

- `is_numeric`: Logical flag indicating whether predictor is
  continuous/numeric.

## See also

\[cox_multi()\], \[cox_check()\], \[km_single()\], \[cbe_cox_table()\],
\[plot_cox_forest()\], \[plot_cox_survival()\], \[plot_cox_marginal()\]

## Examples

``` r
df <- transform(survival::lung, outcome = survival::Surv(time, status))
fit <- cox_single(df, feature = "age")
fit
#> =======================================================
#> Cox PH Model for: age (age)
#> =======================================================
#> 
#> Proportional Hazards Test:
#> Test of the proportional hazards assumption yields p = 0.556. Therefore, the proportional hazards assumption is not violated. 
#> 
#> Coefficients:
#> # A tibble: 1 × 6
#>   Variable Level           Role         HR `95% CI`    p.value
#>   <chr>    <chr>           <chr>     <dbl> <chr>       <chr>  
#> 1 age      1-unit increase Covariate  1.02 1.00 – 1.04 0.042  
#> 
#> Clinical Interpretation:
#> The hazard ratio for age is 1.02 (95% CI 1 – 1.04). For each one-unit increase in age, the risk of the event increases by 1.9%. The p-value indicates that this association is statistically significant. 
```
