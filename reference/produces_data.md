# Check if a FileOutputs object produces datasets (outputs an rds, xlsx, etc. file)

Check if a FileOutputs object produces datasets (outputs an rds, xlsx,
etc. file)

## Usage

``` r
produces_data(obj)
```

## Arguments

- obj:

  A FileOutputs object.

## Value

Logical.

## Examples

``` r
mod <- FileOutputs("m", "m.qmd", output = list(FilePath("out", "res.rds")))
produces_data(mod)
#> [1] TRUE
```
