# Autoplot Method for Key Integrity

Autoplot Method for Key Integrity

## Usage

``` r
# S3 method for class 'cbe_key_integrity'
autoplot(object, ...)
```

## Arguments

- object:

  A
  [`check_key_integrity`](https://jkylearmstrong.github.io/TempleCBE/reference/database_relationships.md)
  object.

- ...:

  Additional arguments passed to methods.

## Value

A ggplot2 object.

## Examples

``` r
db <- list(
  patients = data.frame(id = 1:3, age = c(40, 50, 60)),
  labs = data.frame(id = c(1, 2, 2), crp = c(1.2, 3.4, 2.8))
)
ki <- check_key_integrity(db, id_col = "id")
ggplot2::autoplot(ki)
```
