# Variance Stabilizing Normalization

This function is a wrapper around
[`limma::normalizeVSN()`](https://rdrr.io/pkg/limma/man/normalizeVSN.html).
Evidence proved that this method performs well in reducing noise and
boosting differential expression detection. Log-transformation is not
needed for downstream statistical analysis, for this normalization
method performs a log-like transformation internally. Due to the same
reason, fold change estimates will be severely distorted. Please use
this method with caution. See [this
paper](https://doi.org/10.1093/bib/bbw095) for more information.

## Usage

``` r
normalize_vsn(x, by = NULL, ..., seed = 123)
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

- ...:

  Additional arguments to pass to
  [`limma::normalizeVSN()`](https://rdrr.io/pkg/limma/man/normalizeVSN.html).

- seed:

  Non-negative integer seed for random number generation. Default is
  `123`. The caller's random state is restored, including on errors.

## Value

A container of the same class as `x`, with a normalized expression
matrix.

## Details

At least 42 variables should be provided for this method. This follows
the convention of the `vsn` package.

## See also

[data_scales](https://glycoverse.github.io/glyclean/dev/reference/data_scales.md)
for working domains and supported input scales.
