# Path to the Bundled Temple brand.yml

A copy of the quarto_temple_brand extension's `brand.yml`, for tools
that read brand files directly, such as
[`quarto::theme_brand_ggplot2()`](https://quarto-dev.github.io/quarto-r/reference/theme_helpers.html)
or `bslib::bs_theme(brand = )`.

## Usage

``` r
temple_brand_path()
```

## Value

Path to `brand.yml` inside the installed package.

## Examples

``` r
temple_brand_path()
#> [1] "/tmp/Rtmpgu5jLd/temp_libpath22cf2c1f2e06/TempleCBE/brand/brand.yml"
```
