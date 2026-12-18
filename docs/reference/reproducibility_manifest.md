# Record the metadata needed to reproduce a simulation

`reproducibility_manifest()` gathers the seed, a checksum of the
specification, the R version, the platform, and the versions of the
packages involved. `write_reproducibility_manifest()` saves it as YAML.

## Usage

``` r
reproducibility_manifest(spec, raw_results = NULL, summary = NULL)

write_reproducibility_manifest(manifest, path)
```

## Arguments

- spec:

  A simulation specification created by
  [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md)
  or
  [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md).

- raw_results, summary:

  Optional raw results and metric summary, used only to record their row
  counts.

- manifest:

  A manifest created by `reproducibility_manifest()`.

- path:

  File to write.

## Value

`reproducibility_manifest()` returns a named list with the elements
`generated_at`, `study_name`, `study_type`, the rationale fields,
`seed`, `spec_checksum`, `raw_results_rows`, `summary_rows`, `r` (R
version, platform, and operating system), `packages` (installed
versions, `NA` when a package is absent), and `session_info`.

`write_reproducibility_manifest()` returns `path`, invisibly, and is
called for the side effect of writing the file.

## Examples

``` r
spec <- ols_sim_spec(n = 50, reps = 5, betas = 0.2)
manifest <- reproducibility_manifest(spec)
manifest$seed
#> [1] 20260608
manifest$r
#> $version
#> [1] "4.6.1"
#> 
#> $platform
#> [1] "aarch64-apple-darwin23"
#> 
#> $os
#> [1] "Darwin 25.6.0"
#> 

path <- tempfile(fileext = ".yml")
write_reproducibility_manifest(manifest, path)
unlink(path)
```
