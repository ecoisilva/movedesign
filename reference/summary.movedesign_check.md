# Summarise study design diagnostics

Prints the result of
[`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md):
whether the replicate count settles the accuracy verdict, then one block
per target giving its verdict, the share of simulated studies that
landed within the threshold, and what to do about it.

## Usage

``` r
# S3 method for class 'movedesign_check'
summary(object, color = TRUE, ...)
```

## Arguments

- object:

  A `movedesign_check` object from
  [`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md).

- color:

  Logical. Emit ANSI styling.

- ...:

  Unused.

## Value

`object`, invisibly.

## Details

**Study design diagnostics:** gives the tags evaluated and the
replicates run, against the count needed for the verdict to hold. Where
that count has not been reached, no verdict about the design is
reported.

**Each target** then gets its verdict, the share of simulated studies
that landed within the threshold, and the options for moving forward. A
check marks the criterion met, a cross marks it unmet, and a tilde marks
it undecided at the replicates available, which is neither a pass nor a
failure.

## See also

[`md_check()`](https://ecoisilva.github.io/movedesign/reference/md_check.md)
