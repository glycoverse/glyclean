# Median Quotient Normalization

This approach is based on the calculation of the dilution factor of each
sample with respect to a reference sample. Here, the reference sample
was calculated as the median value of each glycan's abundance across all
measured samples. For each sample, a vector of quotients was then
obtained by dividing each glycan measure by the corresponding value in
the reference sample. The median of these quotients was then used as the
sample's dilution factor, and the original sample values were
subsequently divided by that value. The underlying assumption is that
the diﬀerent intensities observed across individuals are imputable to
diﬀerent amounts of the biological material in the collected samples.
See [this paper](https://dx.doi.org/10.1021/ac051632c) for more
information.

## Usage

``` r
normalize_median_quotient(x, by = NULL)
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
  (string) or a factor/vector specifying group assignments for each
  sample. Optional. If provided, the normalization will be performed
  within each group.

## Value

A container of the same class as `x`, with a normalized expression
matrix.

## See also

[data_scales](https://glycoverse.github.io/glyclean/dev/reference/data_scales.md)
for working domains and supported input scales.
