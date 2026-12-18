# Write an APA-style table to a file

`write_apa_tables()` writes Markdown and `write_apa_html()` writes a
styled HTML document. `write_apa_word()` writes the same HTML to a
`.doc` file that Microsoft Word and similar word processors open as an
editable table.

## Usage

``` r
write_apa_tables(apa_table, path)

write_apa_html(apa_table, path)

write_apa_word(apa_table, path)
```

## Arguments

- apa_table:

  Table object created by
  [`apa_metric_table()`](https://marcusharrisphd.com/mcsimr/reference/apa_metric_table.md).

- path:

  File to write. Missing parent directories are created.
  `write_apa_word()` appends `.doc` when `path` has no `.doc` or `.html`
  extension.

## Value

The path written, invisibly. Called for the side effect of writing the
file.

## Examples

``` r
spec <- ols_sim_spec(n = c(50, 100), reps = 20, betas = c(0.2, 0))
summary <- summarize_ols_results(run_ols_simulation(spec))
apa <- apa_metric_table(summary, metrics = c("bias", "rmse", "coverage"))

dir <- file.path(tempdir(), "mcsimr-tables")
write_apa_tables(apa, file.path(dir, "table.md"))
write_apa_html(apa, file.path(dir, "table.html"))
write_apa_word(apa, file.path(dir, "table.doc"))
list.files(dir)
#> [1] "table.doc"  "table.html" "table.md"  
unlink(dir, recursive = TRUE)
```
