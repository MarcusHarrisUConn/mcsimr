# Inspect and install optional CRAN packages used across the mcsimr suite

`mcsimr` keeps its core dependencies minimal so every built-in
simulation runs out of the box. Several workflows (the interactive Shiny
workbench, paper-faithful classification engines for Harris & McCoach
(2025), Quarto project export, and optional external modeling packages)
can leverage additional CRAN packages when installed.

## Usage

``` r
mcsimr_optional_packages(
  group = c("all", "workbench", "classification", "reporting", "modeling")
)

install_mcsimr_extras(
  group = c("all", "workbench", "classification", "reporting", "modeling"),
  packages = NULL,
  repos = getOption("repos"),
  quiet = FALSE,
  ...
)
```

## Arguments

- group:

  Optional package group to inspect or install: `"all"` (default),
  `"workbench"` (`shiny`, `bslib`), `"classification"` (`rpart`,
  `partykit`, `evtree`, `fastcluster`, `mclust`), `"reporting"`
  (`knitr`, `rmarkdown`, `quarto`, `targets`), or `"modeling"` (`lme4`,
  `mirt`, `ordinal`).

- packages:

  Optional character vector of specific package names from
  `mcsimr_optional_packages("all")$package` to install. When supplied,
  overrides `group`.

- repos:

  CRAN repository URL(s) passed to
  [`utils::install.packages()`](https://rdrr.io/r/utils/install.packages.html).
  Defaults to `getOption("repos")` (falling back to
  `"https://cloud.r-project.org"` if unset or `"@CRAN@"`).

- quiet:

  Logical; passed to
  [`utils::install.packages()`](https://rdrr.io/r/utils/install.packages.html).

- ...:

  Additional arguments passed to
  [`utils::install.packages()`](https://rdrr.io/r/utils/install.packages.html).

## Value

`mcsimr_optional_packages()` returns a data frame with columns
`package`, `group`, `installed`, `version`, and `purpose`.

`install_mcsimr_extras()` invisibly returns the updated data frame from
`mcsimr_optional_packages()`.

## Details

`mcsimr_optional_packages()` reports which optional CRAN packages are
installed on the current machine and what each package provides.
`install_mcsimr_extras()` installs only the missing packages from a
vetted allowlist of optional CRAN packages when explicitly called by the
user.

## Examples

``` r
mcsimr_optional_packages("classification")
#>       package          group installed version
#> 1       rpart classification      TRUE  4.1.27
#> 2    partykit classification      TRUE   1.3.2
#> 3      evtree classification      TRUE   1.0.8
#> 4 fastcluster classification      TRUE   1.3.0
#> 5      mclust classification      TRUE   6.1.4
#>                                                                                                    purpose
#> 1                 Weighted CART classification trees with cross-validated pruning (Harris & McCoach, 2025)
#> 2                               Conditional inference trees via partykit::ctree() (Harris & McCoach, 2025)
#> 3   Globally optimal evolutionary classification trees via evtree::evtree() (replaces subsampled fallback)
#> 4 Exact O(N)-memory Ward/complete hierarchical clustering at N = 100,000 (replaces micro-cluster fallback)
#> 5                             Gaussian finite mixture modeling for custom latent profile / mixture studies

if (interactive()) {
  install_mcsimr_extras("classification")
}
```
