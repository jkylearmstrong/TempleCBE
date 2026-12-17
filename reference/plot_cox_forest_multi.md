# Forest Plot of Hazard Ratios for a Multivariable Cox Model

Generates a forest plot from a \[cox_multi()\] result, grouping terms
into per-variable blocks (facets) so factor levels stay visually
attached to their parent variable.

## Usage

``` r
plot_cox_forest_multi(
  x,
  color = "#A41E35",
  scale = c("hr", "log_hr"),
  color_by = c("none", "significance"),
  order_by = c("none", "magnitude", "pvalue"),
  x_limits = NULL,
  x_breaks = NULL,
  title = NULL,
  caption = NULL,
  base_size = 13,
  label_map = NULL,
  style = NULL,
  exponentiate = NULL,
  log_scale = FALSE,
  sig_level = 0.05
)
```

## Arguments

- x:

  A `cbe_cox_multi` object from \[cox_multi()\].

- color:

  Primary color for points and error bars (default: Temple Cherry
  `"#A41E35"`).

- scale:

  One of `"hr"` (default; plots hazard ratios with a reference line
  at 1) or `"log_hr"` (log-transforms `hr_col`/`low_col`/`high_col` for
  plotting, with a reference line at 0). Equivalent to
  `exponentiate = TRUE` and `FALSE`; kept for existing code. Give
  `scale` or `exponentiate`, not both with different meanings.

- color_by:

  One of `"none"` (default), `"significance"`, which colors points/error
  bars by whether `p_col` is below `sig_level` (a term is significant
  when `p < sig_level`; a missing p-value counts as not significant) and
  adds a legend, or `"p_tier"`, which colors and shapes the points by
  p-value tier (see `p_breaks`).

- order_by:

  One of `"none"` (default), `"magnitude"`, or `"pvalue"`, applied
  within each variable's block. See \[plot_cox_forest()\].

- x_limits:

  Optional 2-element numeric vector for x-axis limits.

- x_breaks:

  Optional numeric vector of axis break points.

- title:

  Optional plot title.

- caption:

  Optional plot caption.

- base_size:

  Base font size (default: 13).

- label_map:

  Optional label mapping (see \[cbe_labels()\]).

- style:

  Optional label style (\`"short"\` or \`"full"\`).

- exponentiate:

  \`NULL\` (default: follow \`scale\`), \`TRUE\` to show hazard ratios
  (reference line at 1) or \`FALSE\` to show the raw coefficients,
  \`log(HR)\` (reference line at 0, linear axis). The columns you pass
  are always on the HR scale; this only chooses what is displayed, and
  the confidence limits are transformed with the estimate.

- log_scale:

  Logical. With hazard ratios, \`TRUE\` draws the axis on a log scale
  (reference line still at 1, so equal ratios in either direction are
  the same distance from it). This is a separate choice from
  \`exponentiate\`; \`log_scale = TRUE\` with \`exponentiate = FALSE\`
  is an error, because the coefficients are already logs. All HR and
  confidence limits must be positive.

- sig_level:

  Significance threshold for \`color_by = "significance"\` (default
  0.05).

## Value

A ggplot2 object.

## See also

\[cox_multi()\], \[plot_cox_forest()\]

## Examples

``` r
fit <- cox_multi(
  survival::lung,
  formula = survival::Surv(time, status) ~ age + sex
)
plot_cox_forest_multi(fit)
```
