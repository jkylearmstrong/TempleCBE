# Plot and Tabulate the Workflows of an Imputation Tuning Run

\`plot_tune_grid_rmse()\` shows the cross-validated RMSE (mean and one
standard error) of every tuning candidate, grouped by workflow, with the
null-model RMSE as a dashed line. \`tbl_tune_best_model()\` lists the
best candidate of each workflow with its RMSE and its RSE against the
null model.

## Usage

``` r
plot_tune_grid_rmse(x)

tbl_tune_best_model(x, digits = 3)
```

## Arguments

- x:

  A \[tune_impute_workflows()\] result.

- digits:

  Decimals in the table.

## Value

\`plot_tune_grid_rmse()\`: a \`ggplot2\` object.
\`tbl_tune_best_model()\`: a tibble with \`rank\`, \`workflow\`,
\`rmse\`, \`std_err\`, \`n_folds\`, \`null_rmse\`, \`rse\` and
\`selected\`.

## See also

\[tune_impute_workflows()\], \[plot_imputed_vs_observed()\]

## Examples

``` r
# \donttest{
df <- data.frame(x = c(1, NA, 3, 4, 5, 6), y = 1:6, z = c(2, 4, 5, 7, 8, 9))
res <- tune_impute_workflows(df, target = "x", v = 2)
#> Error: At least 10 rows with an observed `x` are needed.
plot_tune_grid_rmse(res)
#> Error: object 'res' not found
# }
```
