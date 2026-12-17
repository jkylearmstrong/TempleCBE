# Print Method for cbe_cox_multi Object

Print Method for cbe_cox_multi Object

## Usage

``` r
# S3 method for class 'cbe_cox_multi'
print(x, ...)
```

## Arguments

- x:

  Object of class `cbe_cox_multi`

- ...:

  Additional arguments (unused)

## Value

Invisibly returns the input `x` object.

## Examples

``` r
fit <- cox_multi(survival::lung, formula = survival::Surv(time, status) ~ age + sex)
print(fit)
#> =======================================================
#> Multivariable Cox PH Model: age, sex
#> =======================================================
#> 
#> Converged: Yes (3 iterations)
#> 
#> Proportional Hazards Test:
#> Per-term proportional hazards tests: age (p = 0.647, not violated); sex (p = 0.106, not violated).
#> Global test of the proportional hazards assumption yields p = 0.250 (not violated). 
#> 
#> Coefficients:
#> # A tibble: 2 × 7
#>   Variable Level           Role         HR `log(HR)` `95% CI`    p.value
#>   <chr>    <chr>           <chr>     <dbl>     <dbl> <chr>       <chr>  
#> 1 age      1-unit increase Covariate  1.02     0.017 1.00 – 1.04 0.065  
#> 2 sex      1-unit increase Covariate  0.6     -0.513 0.43 – 0.83 0.002  
```
