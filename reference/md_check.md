# Study design diagnostics across replicates

Evaluates whether a replicated design puts a single study's relative
error inside `error_threshold`, and whether enough replicates were run
for that assessment to hold. Returns diagnostics and draws the coverage
panel, with precision and replicate panels available on request.

## Usage

``` r
md_check(
  obj,
  m = NULL,
  error_threshold = NULL,
  precision_width = NULL,
  spread = c("sd", "quantile"),
  plot = TRUE,
  plot_what = c("coverage", "all", "precision", "replicates"),
  pal = c("#007d80", "#A12C3B")
)
```

## Arguments

- obj:

  A `movedesign` object returned by
  [`md_run()`](https://ecoisilva.github.io/movedesign/reference/md_run.md)
  or
  [`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md).

- m:

  Number of tags (individuals) to evaluate. Defaults to the largest
  available sample size, or to the largest sample size shared across
  groups.

- error_threshold:

  Numeric. Maximum allowed absolute relative error. The predicted range
  for a new study is tested against it. Defaults to `0.05` (5%).

- precision_width:

  Numeric. Maximum allowed width of the spread across replicates.
  Reported alongside the verdict and drawn in the precision panel; it
  does not decide sufficiency. Defaults to `2 * error_threshold`.

- spread:

  Method used to estimate the spread across replicates. `"sd"` builds
  the range as `mean +/- t * SD * sqrt(1 + 1/n)` and assumes a symmetric
  distribution. `"quantile"` uses empirical quantiles and makes fewer
  distributional assumptions, but estimates of the tails may be unstable
  when replicate counts are small. If omitted, the method is selected
  according to the replicate count, with a switching threshold chosen to
  reduce the likelihood of using different methods in repeated runs of
  the same design.

- plot:

  Logical. If `TRUE` (default), draw the diagnostic figure.

- plot_what:

  Character. Panels to draw: `"coverage"` (default), `"all"`,
  `"precision"`, or `"replicates"`. The coverage panel carries the
  verdict, the gate and the replicates themselves, so it is the default
  on its own. With `"all"`, the replicate panel is drawn only where the
  verdict is unsettled or settled without margin; naming it overrides
  that rule.

- pal:

  Character vector of length two specifying the colors used to indicate
  whether a criterion is met or unmet, respectively.

## Value

An object of class `movedesign_check`. The
[`summary()`](https://rdrr.io/r/base/summary.html) method reports the
diagnostic verdicts and the options for moving forward, while
`summary(x, verbose = TRUE)` additionally reports the test, why no
verdict is available where that applies, and the numbers behind it. The
main components are:

- `diagnostics_table`:

  A data frame with one row per target and group, containing the
  verdict, the predicted range and its two terms, the gate (`is_stable`,
  `reach_lo`, `reach_hi`, `n_band`), `n_needed`, and `m_needed`.

- `width_by_m`:

  Estimated spread at each evaluated tag sample size.

- `mc_curve`:

  The running mean and the estimated probability that the accuracy
  verdict has settled.

- `plot`:

  The diagnostic figure.

## Details

**The criterion.** One requirement decides whether a design is
sufficient: a study run once should land within `error_threshold` 95% of
the time. The range tested is a prediction interval for one further
replicate, `mean +/- t * SD * sqrt(1 + 1/n)`, so it describes where a
new study lands rather than how well the replicates already run pinned
down their mean.

**The two terms, and the lever each one names.** The range reaches
`|mean| + half-width` from the truth, so coverage decomposes into an
offset and a half-width. These are not separate requirements, they are
the two ways the requirement can fail, and each points at a different
adjustment:

- **Offset (the mean error).** Systematic, and tags do not remove it. It
  follows from the sampling schedule: increasing `dur` may improve home
  range estimation, whereas decreasing `dti` may improve speed
  estimation.

- **Half-width (the spread across replicates).** Variability between
  repeated studies. Increasing the number of tags may reduce it, down to
  the floor set by variation between individuals.

A design can be accurate and still miss half the time, and can be
precise and miss constantly, which is why neither term is checked on its
own.

**The stability gate.** The range is wider at `n` replicates than it
will be once the mean and the SD stop being estimates, so a verdict read
off it could flip as replicates accumulate. The gate compares the range
at `n` replicates against the range it converges to,
`mean +/- 1.96 * SD`, and asks whether both fall on the same side of
`error_threshold`. Agreement means the replicate count is not what
decided the verdict. Disagreement returns no verdict about the design,
and `n_band` reports the count at which the two agree. Both ends are the
same quantity, so the gate charges once for estimating the mean and the
SD; the prediction interval already carries that cost.

**Diagnostic verdicts.** A verdict is assigned to each target and, for
grouped designs, to each group:

- `sufficient`:

  The predicted range for a new study sits inside `error_threshold`, and
  the gate confirms it.

- `inaccurate`:

  Coverage fails and the mean error sits outside the threshold on its
  own. The sampling schedule may need to be adjusted.

- `imprecise`:

  Coverage fails and the spread is too wide to fit inside the threshold
  however it is centred. Increasing the number of tags may help.

- `uncovered`:

  Coverage fails with neither term failing on its own: the offset and
  the half-width together reach past the threshold. Either lever
  applies.

- `unstable`:

  The gate is not passed, so the replicates in hand cannot settle the
  verdict either way. Additional replicates may resolve it, and `n_band`
  reports how many.

- `borderline`:

  Coverage holds, and the interval for the mean error overlaps the
  threshold.

- `imprecise_borderline`:

  Coverage holds, and the interval for the spread width overlaps
  `precision_width`.

- `unknown`:

  Fewer than five replicates are available, so the diagnostics cannot be
  evaluated.

Remedies divide cleanly: `unstable`, `borderline` and
`imprecise_borderline` describe this simulation and are answered with
more replicates. Every other failing verdict describes the design and is
answered with tags or sampling schedule.

**Verdict reliability.** Returned as `n_needed` and `is_settled`, and
drawn in the "Replicates needed" panel. A property of the simulation,
not of the design: the accuracy verdict is settled when a new run with
the same number of replicates would reach the same conclusion at least
95% of the time. This probability increases with the difference between
the mean error and the threshold, so a mean error close to the threshold
may not settle at any replicate count.

**Required tags.** Reported as "Tags projected" by
`summary(verbose = TRUE)`, drawn in the "Precision" panel, and returned
as `m_needed`. Where simulations span several tag counts, the rate at
which spread falls with tag count is fitted from the results rather than
assumed to be `1 / sqrt(m)`, which is optimistic when some variance does
not pool away. No count is projected while the mean error is unmet,
since tags reduce spread but not bias.

**Terminology.** Replicates are repeated draws of a population, whereas
resamples are draws taken within a single population.

## See also

[`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md)
to generate the replicates,
[`md_optimize()`](https://ecoisilva.github.io/movedesign/reference/md_optimize.md)
to search for optimal sampling parameters.

## Examples

``` r
if (interactive()) {

data(buffalo)

input <- md_prepare(
  species = "African buffalo",
  data = buffalo,
  n_individuals = 10,
  dur = list(value = 1, unit = "year"),
  dti = list(value = 1, unit = "day"),
  set_target = "hr",
  which_meta = "mean")

output <- md_replicate(input, n_replicates = 20)

out_check <- md_check(output)
summary(out_check, verbose = TRUE)

# Stricter error threshold, one panel:
md_check(output, error_threshold = 0.02,
         plot_what = "precision")

}
```
