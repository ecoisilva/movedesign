# Summarise a study design output

Print a structured summary of a `movedesign_output` object produced by
[`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md)
or
[`md_stack()`](https://ecoisilva.github.io/movedesign/reference/md_stack.md).
The summary reports the study design, replication settings, estimation
performance for each target metric, and, when `verbose = TRUE`, the
study design diagnostics.

## Usage

``` r
# S3 method for class 'movedesign_output'
summary(
  object,
  verbose = FALSE,
  m = NULL,
  error_threshold = NULL,
  ci = 0.95,
  plot = TRUE,
  pal = c("#007d80", "#A12C3B"),
  color = TRUE,
  ...
)
```

## Arguments

- object:

  A `movedesign_output` object returned by
  [`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md)
  or
  [`md_stack()`](https://ecoisilva.github.io/movedesign/reference/md_stack.md).

- verbose:

  Logical. If `TRUE`, run
  [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
  and print the full diagnostics. This can also display the diagnostic
  plot when `plot = TRUE`. If `FALSE` (default), only the status is
  printed.

- m:

  Numeric (Optional). If provided, restricts the results to a specific
  number of tags (`m`). Defaults to `NULL`, which uses the largest
  number of tags available.

- error_threshold:

  Numeric. Upper limit of the relative error in estimation (e.g., `0.05`
  for 5%) deemed acceptable.

- ci:

  Confidence level for the intervals. Applied to both the narrow
  confidence bars and wide prediction bands. Must be between `0` and
  `1`. Default: `0.95` (95%).

- plot:

  Logical. If `TRUE` (default), generates the diagnostic plot of
  replicate errors against the accuracy threshold and the allowed
  precision width.

- pal:

  Character vector of color(s) of the plot, such as
  `c("#007d80", "#A12C3B")`) (default).

- color:

  Logical. Emit ANSI styling. The print method calls this with `FALSE`.

- ...:

  Additional arguments

## See also

[`md_replicate()`](https://ecoisilva.github.io/movedesign/reference/md_replicate.md),
[`md_stack()`](https://ecoisilva.github.io/movedesign/reference/md_stack.md)
to generate results.
[`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
to inspect the diagnostics directly.
[`md_compare()`](https://ecoisilva.github.io/movedesign/reference/md_compare.md)
to compare designs.

## Examples

``` r
if(interactive()) {

data(buffalo)

input <- md_prepare(
  species = "African buffalo",
  data = buffalo,
  n_individuals = 5,
  dur = list(value = 1, unit = "month"),
  dti = list(value = 1, unit = "day"),
  set_target = "hr",
  which_meta = "mean")

output <- md_replicate(input, n_replicates = 20)

# Print standard summary:
summary(output)

# Run full diagnostics:
summary(output, verbose = TRUE)

}
```
