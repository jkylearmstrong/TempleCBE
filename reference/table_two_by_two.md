# Formatted 2x2 Contingency Table with Exact Test

Builds an institutional 2x2 contingency table with row counts, row
percentages, marginal totals, odds ratio estimates, confidence
intervals, and exact test p-values. If any cell count is zero, it
automatically defaults to the mid-p version of Central Fisher's exact
test (`midp = TRUE`).

## Usage

``` r
table_two_by_two(
  data,
  row_var,
  col_var,
  row_label = row_var,
  col_label = col_var,
  midp = NULL,
  conf.level = 0.95
)
```

## Arguments

- data:

  Data frame containing the categorical variables.

- row_var:

  Character name of the row variable.

- col_var:

  Character name of the column variable.

- row_label:

  Optional display label for the row variable.

- col_label:

  Optional display label for the column variable.

- midp:

  Logical or `NULL` (default). If `NULL`, defaults to `TRUE` when any
  cell in the 2x2 table is zero, and `FALSE` otherwise.

- conf.level:

  Confidence level for the odds ratio confidence interval (default
  0.95).

## Value

A list containing:

- table:

  Tibble with formatted cells and marginal totals.

- p_value:

  Exact test p-value.

- estimate:

  Estimated odds ratio.

- conf.int:

  Confidence interval for the odds ratio.

- method:

  Test method name.

- midp:

  Logical indicating whether mid-p adjustment was used.

- has_zero:

  Logical indicating whether any table cell had zero count.

- note:

  Formatted institutional table note.

## Examples

``` r
table_two_by_two(mtcars, row_var = "am", col_var = "vs")
#> $table
#> # A tibble: 3 × 4
#>   am    `0`      `1`      Total
#>   <chr> <chr>    <chr>    <chr>
#> 1 0     12 (63%) 7 (37%)  19   
#> 2 1     6 (46%)  7 (54%)  13   
#> 3 Total 18 (56%) 14 (44%) 32   
#> 
#> $p_value
#> [1] 0.4726974
#> 
#> $estimate
#> [1] 1.956055
#> 
#> $conf.int
#> [1] 0.3997 8.5507
#> attr(,"conf.level")
#> [1] 0.95
#> attr(,"conf.limit.prec")
#> attr(,"conf.limit.prec")$estimate
#> [1] 0.399722 8.550669
#> attr(,"conf.level")
#> [1] 0.95
#> 
#> attr(,"conf.limit.prec")$lower
#> [1] 0.399722 0.399732
#> 
#> attr(,"conf.limit.prec")$upper
#> [1] 8.550668 8.550669
#> 
#> 
#> $method
#> [1] "Fisher's exact test"
#> 
#> $midp
#> [1] FALSE
#> 
#> $has_zero
#> [1] FALSE
#> 
#> $note
#> [1] "n = 32. Cells are n (row %). Fisher's exact test, p = 0.473 (unadjusted)."
#> 
```
