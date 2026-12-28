# Print Method for cbe_cox_check Object

Print Method for cbe_cox_check Object

## Usage

``` r
# S3 method for class 'cbe_cox_check'
print(x, ...)
```

## Arguments

- x:

  Object of class `cbe_cox_check`

- ...:

  Additional arguments (unused)

## Value

Invisibly returns the input `x` object.

## Examples

``` r
fit <- survival::coxph(survival::Surv(time, status) ~ age, data = survival::lung)
print(cox_check(fit))
#> Proportional Hazards Assumption Check
#> --------------------------------------
#> Test of the proportional hazards assumption yields p = 0.556. Therefore, the proportional hazards assumption is not violated. 
#> 
#>            chisq df         p
#> age    0.3461193  1 0.5563182
#> GLOBAL 0.3461193  1 0.5563182
```
