# Plot Replicate Scatter Plots

Randomly draw replicate sample pairs and plot log2 intensity scatter
plots. The plot title shows sample names, and the subtitle reports the
R2 value.

## Usage

``` r
plot_rep_scatter(exp, rep_col, n_pairs = 9, seed = 123)
```

## Arguments

- exp:

  A
  [`glyexp::GlycomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycomicSE.html),
  [`glyexp::GlycoproteomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycoproteomicSE.html),
  or
  [`SummarizedExperiment::SummarizedExperiment()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  object.

- rep_col:

  Column name in
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  used to define replicate groups. Samples with the same value in this
  column are treated as replicates (e.g.
  `c("A", "A", "A", "B", "B", "B")` indicates three replicates for
  sample A and three for sample B).

- n_pairs:

  Number of replicate pairs to draw at random.

- seed:

  Non-negative integer seed for random number generation. Default is
  `123`. The caller's random state is restored, including on errors.

## Value

A patchwork object containing replicate scatter plots.

## See also

[data_scales](https://glycoverse.github.io/glyclean/dev/reference/data_scales.md)
for working domains and supported input scales.

## Examples

``` r
library(SummarizedExperiment)

exp <- glyexp::real_experiment
replicate <- rep(c("A", "B"), length.out = ncol(exp))
colData(exp)$replicate <- replicate
plot_rep_scatter(exp, rep_col = "replicate", n_pairs = 4)

```
