# Print Method for cbe_km Object

Print Method for cbe_km Object

## Usage

``` r
# S3 method for class 'cbe_km'
print(x, ...)
```

## Arguments

- x:

  Object of class `cbe_km`

- ...:

  Additional arguments (unused)

## Value

Invisibly returns the input `x` object.

## Examples

``` r
df <- transform(survival::lung, outcome = survival::Surv(time, status))
print(km_single(df, feature = "age"))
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
