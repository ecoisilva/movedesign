# Summarise a study design optimization

Print a structured summary of a `movedesign_optimized` object produced
by
[`md_optimize()`](https://ecoisilva.github.io/movedesign/reference/md_optimize.md).
The summary reports the study design, replication settings, estimation
performance for each target metric, and the study design diagnostics.

## Usage

``` r
# S3 method for class 'movedesign_optimized'
summary(
  object,
  verbose = FALSE,
  error_threshold = NULL,
  m = NULL,
  ci = 0.95,
  plot = TRUE,
  pal = c("#007d80", "#A12C3B"),
  color = TRUE,
  ...
)
```

## Arguments

- object:

  A `movedesign_optimized` object returned by
  [`md_optimize()`](https://ecoisilva.github.io/movedesign/reference/md_optimize.md).

- verbose:

  Logical. If `TRUE`, run
  [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
  and print the full diagnostics. This can also display the diagnostic
  plot when `plot = TRUE`. If `FALSE` (default), only the status is
  printed.

- error_threshold:

  Numeric. Upper limit of the relative error in estimation (e.g., `0.05`
  for 5%) deemed acceptable.

- m:

  Numeric (Optional). If provided, restricts the results to a specific
  number of tags (`m`). Defaults to `NULL`, which uses the largest
  number of tags available.

- ci:

  Confidence level for the intervals. Applied to both the narrow
  confidence bars and wide prediction bands. Must be between `0` and
  `1`. Default: `0.95` (95%).

- plot:

  Logical. If `TRUE` (default), generates the diagnostic plot.

- pal:

  Character vector of color(s) of the plot, such as
  `c("#007d80", "#A12C3B")`) (default).

- color:

  Logical. Emit ANSI styling. The print method calls this with `FALSE`.

- ...:

  Additional arguments
