# Plot Relative Log Expression (RLE) Boxplots

Draw boxplots of relative log expression (log2 intensity minus row
median) for each sample. Optionally color and group samples by a
metadata variable.

## Usage

``` r
plot_rle(exp, by = NULL)
```

## Arguments

- exp:

  A
  [`glyexp::GlycomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycomicSE.html),
  [`glyexp::GlycoproteomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycoproteomicSE.html),
  or
  [`SummarizedExperiment::SummarizedExperiment()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  object.

- by:

  Grouping variable for samples. Can be a column name in
  [`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)
  or a vector/factor with length equal to the number of samples. When
  provided, samples are grouped along the x-axis and boxplots are
  colored by group.

## Value

A ggplot object of RLE boxplots.

## See also

[data_scales](https://glycoverse.github.io/glyclean/dev/reference/data_scales.md)
for working domains and supported input scales.

## Examples

``` r
plot_rle(glyexp::real_experiment)
#> Warning: Removed 4063 rows containing non-finite outside the scale range
#> (`stat_boxplot()`).

plot_rle(glyexp::real_experiment, by = "group")
#> Warning: Removed 4063 rows containing non-finite outside the scale range
#> (`stat_boxplot()`).

```
