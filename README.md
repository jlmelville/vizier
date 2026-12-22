# vizier

<!-- badges: start -->
[![R-CMD-check](https://github.com/jlmelville/vizier/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jlmelville/vizier/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/github/jlmelville/vizier/graph/badge.svg?token=7QJD0e9arV)](https://codecov.io/github/jlmelville/vizier)
[![Last Commit](https://img.shields.io/github/last-commit/jlmelville/vizier)](https://github.com/jlmelville/vizier)
<!-- badges: end -->

An R Package for Visualization of 2D Datasets.

Visualizing datasets in 2D (e.g. via PCA, Sammon Mapping, t-SNE) is much more informative if the
points are colored, using something like:

* Factor levels mapped to different colors.
* A numeric value mapped to a color scale.
* A string encoding a color.

This package is to make doing that a bit easier, using the `graphics::plot` function, a returned
[ggplot2](https://ggplot2.tidyverse.org/) object, or the [plotly](https://plotly.com/r/) JavaScript
library. When you pass a data frame, Vizier prefers a column of literal colors,
then a factor with observed values, then a character column with at least two
distinct labels and a repeat. The last suitable column of the preferred type wins.
Use `verbose = TRUE` to see which column was selected.

## Installing

Building from source requires a C++17 compiler.

```R
install.packages("pak")
pak::pak("jlmelville/vizier")
library(vizier)
```

## Documentation

```R
?embed_plot
?embed_ggplot
?embed_plotly
```

The pkgdown site has longer guides:

* [Getting started](https://jlmelville.github.io/vizier/articles/getting-started.html)
* [Color schemes](https://jlmelville.github.io/vizier/articles/color-schemes.html)
* [Graph overlays](https://jlmelville.github.io/vizier/articles/graph-overlays.html)

## Example

Create a plot of the first two principal components (PCA) for the `iris` dataset:

```R
pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
```

Simplest use of `embed_plot`: pass in data frame and it will use the last (in this case, only)
factor column it finds. The default palette puts the pale grey from `Polychrome 36` last.

```R
embed_plot(pca_iris$x, iris)
```

![Default embed plot result](man/figures/embed_ex.png "embed_plot(pca_iris$x, iris)")

For a species legend in the upper right, use
`embed_plot(pca_iris$x, iris, legend = "topright")`.

If you'd like a ggplot object, install ggplot2 with `install.packages("ggplot2")`.
You can give the legend a title with `labs()`.

```R
embed_ggplot(pca_iris$x, iris, cex = 2) + ggplot2::labs(color = "Species")
```

![Iris PCA with a species legend. The two groups on the right overlap.](man/figures/embed_ggplot.png)

Numeric cluster labels such as `factor(c(1, 9, 1, 9))` are categories. A vector of
R color names supplies literal colors unless you pass it directly with a named
`color_scheme`. Use `colors` to specify colors explicitly.

To draw a graph, pass the result of
[`embed_edges()`](https://jlmelville.github.io/vizier/reference/embed_edges.html)
to `overlays`. For a bundled overview you can reuse across plots, see
[`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.html).

For more examples, see the
[Getting started](https://jlmelville.github.io/vizier/articles/getting-started.html) article.

## License

[GPL (>= 3)](https://www.gnu.org/licenses/gpl-3.0.en.html). The code for the
`turbo` color scheme is from <https://gist.github.com/jlmelville/be981e2f36485d8ef9616aef60fd52ab>
and is licensed under Apache 2.

## See Also

* More example datasets that I've used these functions with can be found in the
[snedata](https://github.com/jlmelville/snedata) package.
* [quadra](https://github.com/jlmelville/quadra) for assessing the results quantitatively.
