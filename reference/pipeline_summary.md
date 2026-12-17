# Produce an executive summary of the computational pipeline

Summarizes total nodes, edges, staleness status, artifact role counts,
and a stage-by-role breakdown table.

## Usage

``` r
pipeline_summary(object)

summarize_pipeline(object)
```

## Arguments

- object:

  A tbl_graph, igraph, or list of FilePath objects.

## Value

Invisibly returns a tibble of the stage breakdown.

## Examples

``` r
raw <- FilePath("raw", "raw.csv", stage = "ingest")
mod <- FileOutputs("mod", "mod.qmd", dependencies = list(raw), stage = "model")
pipeline_summary(list(raw, mod))
#> ========================================================================
#>                       Computational Pipeline Summary                    
#> ========================================================================
#> Total Nodes: 2 | Total Edges: 1 | Stale Nodes: 0 (All Up-To-Date)
#> 
#> Artifact Roles:
#>   - report_source             :  1
#>   - unspecified               :  1
#> 
#> Pipeline Stages Breakdown:
#>   stage Reports Data_Files Helpers Total
#>  ingest       0          0       0     1
#>   model       1          0       0     1
#> ========================================================================
```
