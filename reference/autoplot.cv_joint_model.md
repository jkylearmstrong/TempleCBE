# Autoplot Method for Cross-Validated Joint Models

Visualizes comparative predictive performance across paradigms, plotting
the distribution of Integrated Brier Scores and Concordance.

## Usage

``` r
# S3 method for class 'cv_joint_model'
autoplot(object, ...)
```

## Arguments

- object:

  A `cv_joint_model` object.

- ...:

  Additional arguments.

## Value

A ggplot2 object.

## Examples

``` r
# \donttest{
cv_res <- cv_joint_model(survival::lung, formula = survival::Surv(time, status) ~ age + sex, v = 2)
#> Error in purrr::map(fold_items, run_fold): ℹ In index: 1.
#> Caused by error:
#> ! `group` must be the name of a column in `data`.
ggplot2::autoplot(cv_res)
#> Error: object 'cv_res' not found
# }
```
