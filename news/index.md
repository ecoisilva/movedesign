# Changelog

## movedesign 0.3.4

### Breaking changes

- [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
  dropped `tol` and `n_converge`. The verdict now rests on a single
  criterion, so neither a tolerance nor a number of steps applies.
- [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
  returns a different `diagnostics_table`: `verdict`, `is_stable`,
  `is_settled`, `n_needed` and `m_needed` replace `has_converged`, and
  the object no longer carries `tolerance` or `n_converge`.
- [`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md)
  dropped `.seeds`. Replicate seeds derive from a single integer,
  supplied as `.seed` or taken from the design’s own seed.

### New features

- [`md_simulate()`](https://ecoisilva.github.io/movedesign/reference/md_simulate.md)
  and
  [`md_prepare()`](https://ecoisilva.github.io/movedesign/reference/md_prepare.md)
  gained limitations: fix success rate, deployment disruption, and
  location error. These are reported by
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`print()`](https://rdrr.io/r/base/print.html).
- The report box now states study design quality as **accuracy** (is the
  mean error within the error threshold?) and **precision** (do
  replicates agree with one another?).
- [`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md)
  gained `auto_replicate` and `auto_max`.

### Improvements

- [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
  now judges a design on one criterion: whether a study run once lands
  within `error_threshold` 95% of the time. The range tested is a
  prediction interval for one further replicate.
- The reported error band now states the population sample size it was
  computed at, per group where groups are used.
- [`md_prepare()`](https://ecoisilva.github.io/movedesign/reference/md_prepare.md)
  and
  [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
  warn below five tags, or five per group, where the spread across
  replicates cannot be estimated.

### Bug fixes

- Fixed the stability check pooling group-level errors into the
  population-level verdict.
- Fixed an error in the report box when no target produced usable
  outputs.
- Fixed leave-one-out resampling misaligning its indices, so results
  were attributed to the wrong individuals.
- Fixed a crash when every target returned `NULL` during meta-analysis.
- Fixed the seed being ignored when simulating from selected or uploaded
  data.

## movedesign 0.3.3

CRAN release: 2026-05-27

### New features

- Exported all internal functions, allowing workflows to run directly
  from the command line.
- Introduced new core functions to compare `movedesign` scenarios.  
- Added a `Download R Script` button on the Report tab to replicate the
  `movedesign` workflow.

### Minor improvements

- Improved documentation of core functions.

### Bug fixes

- Fixed minor bugs affecting performance.

## movedesign 0.3.2

CRAN release: 2025-07-30

### New features

- Added new core functions that iteratively simulate movement design
  scenarios.
- Added new plotting functions that highlight convergence diagnostics
  and outputs.
- Implemented S3 classes and methods to represent and manage different
  stages of the study design workflow.

### Minor improvements

- Improved documentation of core functions.
- Internal code optimization to reduce redundancy.

### Bug fixes

- Fixed minor bugs affecting plotting and color palettes.
- Resolved various small issues to improve function stability and user
  experience.

## movedesign 0.3.1

CRAN release: 2025-06-24

### Minor improvements

- Reduced file size for CRAN submission.
- Updated documentation of functions and missing tags to fit CRAN
  guidelines.
- Added properly-formatted reference DOIs.

## movedesign 0.3.0

- Third release of movedesign.

### New features

- Now fully supports multiple simulations within the same workflow.
- Added meta-analyses tab. Users can get mean estimates or compare
  estimates for two different groups (e.g. females/males).
- Users can test a specific number of tags, or get the minimum number of
  tags for a specific output.
- Users can propagate estimate uncertainty from the initial dataset into
  the simulated dataset.

### Minor improvements

- Added outlier plots to Data tabs.
- Added warning messages in case of very low effective sample sizes.
- Report tab also highlights outputs from meta-analyses.

### Bug fixes

- Fixed issue during data upload due to missing argument
  ([\#3](https://github.com/ecoisilva/movedesign/issues/3)).
- Fixed Report tab bug, should now display the correct CIs
  ([\#3](https://github.com/ecoisilva/movedesign/issues/3)).
- Fixed bug where sampling duration/interval did not display correctly
  ([\#5](https://github.com/ecoisilva/movedesign/issues/5)).

## movedesign 0.2.0

- Second release of movedesign.

### New features

- Began support for multiple simulations within the same workflow.
- Expected errors will update to show the mean (and CIs if applicable)
  for multiple simulations.
- Can switch plots for each simulation (both for HR and trajectories).

### Minor improvements

- Updated the tutorial.
- Updated installation vignette and documentation.

### Bug fixes

- Fixed tables and blocks for multiple simulations.
- Added internal validation steps to stop invalid sampling parameters
  from crashing the app.

## movedesign 0.1.1

### New features

- Home range plots now also show the true 95% area.
- Added `citation("movedesign")`.

### Minor improvements

- Added a blocks module.
- Uploading/selecting data optimized.
- Added more alert and error messages when needed.

### Bug fixes

- Uploading incorrectly labeled files no longer crashes the app.
- Fixed a bug in table outputs due to version 0.4.4 of `reactable`.
- Main guided tour should correctly follow new changes.
- `fix_unit()` should now deal properly with speed units.
- `extract_pars()` now works with all current movement models.
- `guess_time()` adjusted for short runs.
- `simulate_gps()` should now run properly when dur_unit is changed, and
  when dur is set to higher values.

## movedesign 0.1.0

- Initial release of movedesign.

### New features

- Guided tours now cover all modules.
- Report now covers scenario where both questions are requested.
- The function `guess_time()` now works for
  [`ctmm::speed()`](https://rdrr.io/pkg/ctmm/man/speed.html) as well.

### Minor improvements

- Changed log-scaling of plot within device tab to `scale_x_log10()`.
- Tests have been added for `abbrv_unit()` and `fix_unit()`.
- Tests have been added with the `shinytest2` framework.

### Bug fixes

- `simulate_gps()` now works properly within the defined limits.
- Fixed a bug with extreme timescale parameters in the sims tab.
- Fixed a bug in table outputs in the sims tab.

## movedesign 0.0.9

- Added a `NEWS.md` file to track changes to the package.
