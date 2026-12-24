# Convert pipeline objects or igraph to a tidygraph tbl_graph

Enables native dplyr verbs (activate, filter, mutate, group_by,
summarise) on computational graphs.

## Usage

``` r
as_pipeline_graph(x, ...)
```

## Arguments

- x:

  A list of FilePath/FileUses/FileOutputs objects, or an igraph object.

- ...:

  Additional arguments passed to tidygraph::as_tbl_graph.

## Value

A tbl_graph object.

## Examples

``` r
raw <- FilePath("raw", "raw.csv")
mod <- FileOutputs("mod", "mod.qmd", dependencies = list(raw), output = list(FilePath("out", "o.rds")))
as_pipeline_graph(list(raw, mod))
#> # A tbl_graph: 3 nodes and 2 edges
#> #
#> # A rooted tree
#> #
#> # Node Data: 3 × 12 (active)
#>   name  label stage artifact_role color   stale path   description renders shape
#>   <chr> <chr> <chr> <chr>         <chr>   <lgl> <chr>  <chr>       <lgl>   <chr>
#> 1 raw   raw   Other unspecified   #EAECEE FALSE raw.c… ""          FALSE   elli…
#> 2 mod   mod   Other report_source #EAECEE FALSE mod.q… ""          TRUE    box  
#> 3 out   out   Other unspecified   #FADBD8 TRUE  o.rds  ""          FALSE   elli…
#> # ℹ 2 more variables: mtime <chr>, title <chr>
#> #
#> # Edge Data: 2 × 4
#>    from    to type       title                   
#>   <int> <int> <chr>      <chr>                   
#> 1     1     2 dependency Dependency: raw → mod   
#> 2     2     3 output     Output: mod produces out
```
