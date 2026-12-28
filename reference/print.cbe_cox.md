# Print Method for cbe_cox Object

Print Method for cbe_cox Object

## Usage

``` r
# S3 method for class 'cbe_cox'
print(x, ...)
```

## Arguments

- x:

  Object of class `cbe_cox`

- ...:

  Additional arguments (unused)

## Value

Invisibly returns the input `x` object.

## Examples

``` r
df <- transform(survival::lung, outcome = survival::Surv(time, status))
print(cox_single(df, feature = "age"))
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
