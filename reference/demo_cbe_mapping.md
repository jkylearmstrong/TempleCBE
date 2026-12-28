# Create Sample Plug-and-Play Mapping Dictionary

Generates a demonstration column mapping table for documentation and
testing.

## Usage

``` r
demo_cbe_mapping()
```

## Value

A tibble with sample mapping entries.

## Examples

``` r
demo_cbe_mapping()
#> # A tibble: 4 × 9
#>   INDEX old      new   X_var Y_var ID_var Time_var duplicate_of duplicate_action
#>   <chr> <chr>    <chr> <lgl> <lgl> <lgl>  <lgl>    <chr>        <chr>           
#> 1 Demo  Subject  subj… FALSE FALSE TRUE   FALSE    NA           NA              
#> 2 Demo  Visit    time… FALSE FALSE FALSE  TRUE     NA           NA              
#> 3 Demo  MAP_mmHg map_… TRUE  FALSE FALSE  FALSE    NA           NA              
#> 4 Demo  Outcome  stat… FALSE TRUE  FALSE  FALSE    NA           NA              
```
