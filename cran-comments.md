## Resubmission

This is a resubmission addressing the feedback from CRAN review:

- Single-quoted all package and software names in `DESCRIPTION` with exact
  case (`'lavaan'`, `'Quarto'`, and `'shiny'`).
- Reformatted references in `DESCRIPTION` to the `authors (year) <doi:...>`
  format with years enclosed in parentheses and commas omitted
  (`Rosseel (2012) <doi:10.18637/jss.v048.i02>` and
  `Morris, White, and Crowther (2019) <doi:10.1002/sim.8086>`).

## Test environments

- local macOS Tahoe 26.7.3 (aarch64-apple-darwin23), R 4.6.1
- GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note

- checking CRAN incoming feasibility ... NOTE: New submission.

All examples, unit tests (729 passing expectations), three vignettes, and the
PDF reference manual passed `R CMD check --as-cran` cleanly with zero errors
and zero warnings. (`spelling::spell_check_package()` and
`urlchecker::url_check()` also reported zero issues.)

## Notes for reviewers

- Functions write files only to paths supplied by the user. Examples, tests,
  and vignettes write to `tempdir()` and remove what they create.
- Functions that modify graphics parameters (`plot_metric_heatmap()`,
  `plot_estimates_boxplot()`, `plot_zip()`, `plot_metric_forest()`,
  `plot_sem_diagram()`, `plot_model_diagram()`, `plot_irt_curves()`,
  `plot_functional_forms()`) restore `par()` on exit when drawing to an active
  device.
- Parallel execution is opt-in. Examples and vignettes use one worker, and the
  tests use at most two.
- Simulation functions derive a seed for every replication from a
  user-supplied base seed via `withr::local_seed()` and `withr::with_seed()`
  so that results are reproducible without modifying `.GlobalEnv`, restoring
  the random number generator state of the calling session on exit.
- `use_mcsimr_app()` launches a 'shiny' application and is only demonstrated
  inside `if (interactive())`.
- `install_mcsimr_extras()` is an explicit opt-in helper that calls
  `utils::install.packages()` only when directly invoked by the user on a
  vetted allowlist of optional CRAN packages; its example is wrapped in
  `if (interactive())` and it is never called automatically.

## Downstream dependencies

There are currently no downstream dependencies.
