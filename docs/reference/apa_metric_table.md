# Format a metric summary as an APA-style table

Relabels the columns of a metric summary, rounds the numeric values, and
renders the result as a Markdown table.

## Usage

``` r
apa_metric_table(
  summary,
  metrics = default_metrics("ols"),
  digits = 3L,
  caption = default_apa_caption()
)
```

## Arguments

- summary:

  Metric summary from
  [`summarize_ols_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md)
  or
  [`summarize_sem_results()`](https://marcusharrisphd.com/mcsimr/reference/summarize_ols_results.md).

- metrics:

  Metrics to include as columns. When omitted, defaults to
  `default_metrics("sem")` for SEM summaries and
  `default_metrics("ols")` for OLS summaries.

- digits:

  Number of decimal places.

- caption:

  Table caption.

## Value

A list with the elements `caption` (character), `table` (a data frame
with display labels as column names and formatted character values), and
`markdown` (a character vector of Markdown table lines).

## See also

[`write_apa_tables()`](https://marcusharrisphd.com/mcsimr/reference/write_apa_tables.md)

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
summary <- summarize_ols_results(run_ols_simulation(spec))
apa <- apa_metric_table(summary, metrics = c("bias", "rmse", "coverage"))
apa$table
#>   Condition   N Predictor r Residual SD Parameter Population Replications
#> 1         1  50       0.000       1.000        x1      0.200           20
#> 3         1  50       0.000       1.000        x2      0.000           20
#> 2         2 100       0.000       1.000        x1      0.200           20
#> 4         2 100       0.000       1.000        x2      0.000           20
#>     Bias  RMSE Coverage
#> 1  0.027 0.148    0.950
#> 3 -0.026 0.162    0.900
#> 2  0.021 0.097    0.950
#> 4 -0.007 0.122    0.900
writeLines(apa$markdown)
#> Table 1
#> Monte Carlo simulation performance metrics by condition and parameter.
#> 
#> | Condition | N | Predictor r | Residual SD | Parameter | Population | Replications | Bias | RMSE | Coverage |
#> | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
#> | 1 |  50 | 0.000 | 1.000 | x1 | 0.200 | 20 | 0.027 | 0.148 | 0.950 |
#> | 1 |  50 | 0.000 | 1.000 | x2 | 0.000 | 20 | -0.026 | 0.162 | 0.900 |
#> | 2 | 100 | 0.000 | 1.000 | x1 | 0.200 | 20 | 0.021 | 0.097 | 0.950 |
#> | 2 | 100 | 0.000 | 1.000 | x2 | 0.000 | 20 | -0.007 | 0.122 | 0.900 |
```
