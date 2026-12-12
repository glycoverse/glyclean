# Remove Constant Variables

Constant variables are variables with the same value in all samples.
Constancy is tested in the current coordinates, including `logx`.

## Usage

``` r
remove_constant(x, by = NULL, strict = FALSE)
```

## Arguments

- x:

  A
  [`glyexp::GlycomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycomicSE.html),
  [`glyexp::GlycoproteomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycoproteomicSE.html),
  or
  [`SummarizedExperiment::SummarizedExperiment()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  object.

- by:

  Either a column name in
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  (string) or a vector specifying group assignments for each sample.

- strict:

  If `FALSE`, remove a variable only if it is constant in all groups. If
  `TRUE`, remove a variable if it is constant in any group. Defaults to
  FALSE.

## Value

A container of the same class as `x`, with filtered variables.

## See also

[`remove_low_var()`](https://glycoverse.github.io/glyclean/dev/reference/remove_low_var.md)

[data_scales](https://glycoverse.github.io/glyclean/dev/reference/data_scales.md)
for working domains and supported input scales.
