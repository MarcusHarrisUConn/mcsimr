# mcsimr: Design, Run, and Report Monte Carlo Simulation Studies

mcsimr organizes a Monte Carlo simulation study around an explicit
specification object, so that the design, the run, and the report stay
in step with one another.

## Workflow

1.  Start from a template with
    [`sem_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/sem_model_presets.md),
    [`ols_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/ols_model_presets.md),
    or
    [`custom_model_presets()`](https://marcusharrisphd.com/mcsimr/reference/custom_model_presets.md),
    or build a specification directly with
    [`sem_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/sem_sim_spec.md)
    (continuous or ordinal/categorical),
    [`ols_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/ols_sim_spec.md),
    or
    [`custom_sim_spec()`](https://marcusharrisphd.com/mcsimr/reference/custom_sim_spec.md)
    (any R data generator and model estimator).

2.  Review the design with
    [`validate_simulation_design()`](https://marcusharrisphd.com/mcsimr/reference/validate_simulation_design.md)
    and
    [`simulation_readiness()`](https://marcusharrisphd.com/mcsimr/reference/simulation_readiness.md),
    and justify replication counts with
    [`plan_replications()`](https://marcusharrisphd.com/mcsimr/reference/plan_replications.md).

3.  Run a quick pilot or full study with
    [`run_simulation_study()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_study.md),
    optionally with parallel workers and checkpoints. Large designs can
    be split with
    [`run_simulation_shard()`](https://marcusharrisphd.com/mcsimr/reference/run_simulation_shard.md).

4.  Inspect `summary(study)`,
    [`simulation_diagnostics()`](https://marcusharrisphd.com/mcsimr/reference/simulation_diagnostics.md),
    and `plot(study)` /
    [`plot_metric()`](https://marcusharrisphd.com/mcsimr/reference/plot_metric.md).

5.  Report and share the study with
    [`apa_metric_table()`](https://marcusharrisphd.com/mcsimr/reference/apa_metric_table.md),
    [`simulation_methods_text()`](https://marcusharrisphd.com/mcsimr/reference/simulation_methods_text.md),
    [`reproducibility_manifest()`](https://marcusharrisphd.com/mcsimr/reference/reproducibility_manifest.md),
    [`simulation_code()`](https://marcusharrisphd.com/mcsimr/reference/simulation_code.md),
    or a rerunnable project from
    [`export_quarto_project()`](https://marcusharrisphd.com/mcsimr/reference/export_quarto_project.md).

The same workflow is available without code through the interactive
'shiny' workbench started by
[`use_mcsimr_app()`](https://marcusharrisphd.com/mcsimr/reference/use_mcsimr_app.md).

## Reproducibility

Every replication is seeded from the base seed, its condition
identifier, and its replication identifier. Results therefore do not
depend on the number of parallel workers, on resuming from checkpoints,
or on how conditions are split into shards. The functions never change
the random number generator state of the calling session.

## See also

Useful links:

- <https://marcusharrisphd.com/mcsimr/>

- <https://github.com/MarcusHarrisUConn/mcsimr>

- Report bugs at <https://github.com/MarcusHarrisUConn/mcsimr/issues>

## Author

**Maintainer**: Marcus Harris <marcus.harris.uconn@gmail.com>
\[copyright holder\]

Authors:

- Marcus Harris <marcus.harris.uconn@gmail.com> \[copyright holder\]
