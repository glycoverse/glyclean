# Minimum Probability Imputation

Impute missing values using random draws from the left-censored gaussian
distribution. Missing values are imputed on the log2 intensity scale and
then transformed back to the original scale.

## Usage

``` r
impute_min_prob(x, by = NULL, q = 0.01, tune.sigma = 1, ..., seed = 123)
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
  sample. Used for grouping when imputing missing values.

- q:

  Quantile used to estimate the lower-intensity center for each sample.
  Default is `0.01`.

- tune.sigma:

  Non-negative multiplier for the standard deviation of the
  left-censored draw distribution. Default is `1`.

- ...:

  Reserved for backward compatibility. Extra arguments are not
  supported.

- seed:

  Non-negative integer seed for random number generation. Default is
  `123`. The caller's random state is restored, including on errors.

## Value

A container of the same class as `x`, with missing values imputed.

## See also

[data_scales](https://glycoverse.github.io/glyclean/dev/reference/data_scales.md)
for working domains and supported input scales.
