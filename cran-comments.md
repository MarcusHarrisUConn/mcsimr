## Submission

This is a new submission.

## Test environments

- local macOS Tahoe 26.6.2 (aarch64), R 4.6.1
- GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note

- checking CRAN incoming feasibility ... NOTE: New submission.
  The words flagged as possibly misspelled in DESCRIPTION (Crowther, Rosseel)
  are author names in the cited references.

## Notes for reviewers

- Functions write files only to paths supplied by the user. Examples, tests,
  and vignettes write to `tempdir()` and remove what they create.
- Parallel execution is opt-in. Examples and vignettes use one worker, and the
  tests use at most two.
- Simulation functions derive a seed for every replication from a
  user-supplied base seed so that results are reproducible. They restore the
  random number generator state of the calling session on exit.
- `use_mcsimr_app()` launches a 'shiny' application and is only demonstrated
  inside `if (interactive())`.

## Downstream dependencies

There are currently no downstream dependencies.
