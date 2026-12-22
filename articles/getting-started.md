# Getting Started

Vizier turns two-dimensional coordinates into a plot and handles common
color mappings for you. This guide starts with a base R plot, then shows
how to color by categories or numbers and how to switch to ggplot2 or
Plotly.

## Make your first plot

Attach Vizier and create two-dimensional coordinates. Here, the
coordinates are the first two principal components of the numeric
columns in `iris`:

``` r

library(vizier)

pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
```

Pass the coordinates and the `iris` data frame to
[`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md):

``` r

embed_plot(pca_iris$x, iris)
```

![Iris PCA scatterplot. Setosa forms a separate cluster on the left.
Versicolor and virginica overlap on the
right.](getting-started_files/figure-html/iris-1.svg)

Vizier finds the factor column `Species` and gives each species a stable
categorical color. A column of literal colors takes priority over a
factor. If neither is present, Vizier looks for a character column with
at least two distinct labels and a repeat, then warns and uses one color
per row. The last eligible column of the preferred type wins. Set
`verbose = TRUE` to see the choice. Omit `x` to color by row without a
warning.

## Choose what color represents

Use a factor for cluster labels such as `1` and `9`. A numeric vector
uses a continuous scale. A logical vector uses the first two colors for
`FALSE` and `TRUE`. When every label is itself a color name, supply a
named `color_scheme` to map the labels to different colors.

Which species is which? Add `legend = "topright"` to put a legend in the
upper right corner. If you change the palette, the legend follows along.

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = grDevices::rainbow,
  legend = "topright",
  title = "iris PCA",
  sub = "rainbow color scheme"
)
```

![The legend identifies setosa in red on the left and the overlapping
versicolor and virginica groups in green and blue on the
right.](getting-started_files/figure-html/iris-title-1.svg)

Choose a spot clear of the points using a position name from
[`graphics::legend()`](https://rdrr.io/r/graphics/legend.html),
e.g. `"bottomleft"`. Leave out `legend` to omit it.

For a crowded plot, reduce opacity with `alpha_scale`:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = grDevices::rainbow,
  alpha_scale = 0.5
)
```

![Iris PCA scatterplot with translucent red, green, and blue points.
Overlapping points appear more
saturated.](getting-started_files/figure-html/iris-alpha-1.svg)

If you already have one color for each observation, pass it through
`colors`. This bypasses category and numeric mapping:

``` r

my_iris_colors <- grDevices::colorRampPalette(
  c("red", "yellow")
)(nrow(iris))

embed_plot(pca_iris$x, colors = my_iris_colors)
```

![Iris PCA scatterplot colored by row order. The left cluster is red and
the overlapping right clusters transition from orange to
yellow.](getting-started_files/figure-html/iris-colors-1.svg)

A single value such as `colors = "blue"` colors every point blue.
Otherwise, provide exactly one color per row.

Pass a numeric vector when color should show magnitude. The
light-to-dark scale below follows petal length:

``` r

embed_plot(
  pca_iris$x,
  iris$Petal.Length,
  color_scheme = "RColorBrewer::Blues"
)
```

![Iris PCA with point color increasing from light to dark blue with
petal length](getting-started_files/figure-html/iris-quant-1.svg)

For a directly supplied numeric vector, `top` keeps only the largest
finite values. This call shows the ten observations with the longest
petals:

``` r

embed_plot(
  pca_iris$x,
  iris$Petal.Length,
  color_scheme = "RColorBrewer::Blues",
  top = 10
)
```

![Ten dark blue points at the far right of the iris PCA, corresponding
to the longest
petals.](getting-started_files/figure-html/iris-top-1.svg)

Ties are resolved by the existing row order. Base graphics keeps the
full coordinate frame. ggplot2 frames the selected rows. For a common
view, pass `xlim = range(pca_iris$x[, 1])` and
`ylim = range(pca_iris$x[, 2])` to both. See the [`embed_plot()`
reference](https://jlmelville.github.io/vizier/reference/embed_plot.md)
for numeric limits, missing-value colors, and the full selection
contract.

## Adjust the coordinate display

On a non-square graphics device, unequal physical units can visually
stretch a cluster. Set `equal_axes = TRUE` to use common limits and
equal units on both axes:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = grDevices::topo.colors,
  equal_axes = TRUE
)
```

![Iris PCA with a common coordinate range and equal units on both
axes](getting-started_files/figure-html/iris-ax-1.svg)

You can replace points with text. Labels work best when they are short
and the data set is small enough to avoid heavy overlap. In ggplot2 and
Plotly, `cex` scales the default text size of 3.87 mm and 12 pixels,
respectively.

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  text = iris$Species,
  cex = 0.75
)
```

![Species names replace points on the iris PCA. Labels overlap heavily
within each cluster.](getting-started_files/figure-html/iris-text-1.svg)

## Extend the plot with ggplot2

Install the optional [ggplot2](https://ggplot2.tidyverse.org/) package
to use
[`embed_ggplot()`](https://jlmelville.github.io/vizier/reference/embed_ggplot.md).
It returns an ordinary ggplot object, so you can add layers, labels, and
themes. For example, add an 80% ellipse around each species:

``` r

iris_ggplot <- embed_ggplot(
  pca_iris$x,
  iris$Species,
  cex = 2,
  title = "iris PCA"
)

iris_ggplot +
  ggplot2::stat_ellipse(level = 0.8, linewidth = 0.8) +
  ggplot2::labs(
    color = "Species",
    subtitle = "80% confidence ellipses"
  ) +
  ggplot2::theme_minimal(base_size = 12)
```

![Iris PCA scatterplot with an 80% ellipse around each species. Setosa
is separate on the left, while versicolor and virginica overlap on the
right.](getting-started_files/figure-html/iris-ggplot-ellipse-1.svg)

Numeric input creates a native continuous ggplot2 scale and colorbar:

``` r

embed_ggplot(
  pca_iris$x,
  iris$Petal.Length,
  cex = 2,
  equal_axes = TRUE,
  title = "iris petal length"
) +
  ggplot2::labs(color = "Petal length") +
  ggplot2::theme_minimal(base_size = 12)
```

![Iris PCA scatterplot with a continuous petal-length colorbar. Short
petals are purple on the left and longer petals transition through green
to yellow on the
right.](getting-started_files/figure-html/iris-ggplot-numeric-1.svg)

## Add interaction with Plotly

Install the optional [Plotly](https://plotly.com/r/) package to use
[`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md).
It follows the same coordinate and color conventions while adding hover
text, categorical legends, and numeric colorbars:

``` r

embed_plotly(
  pca_iris$x,
  iris$Species,
  color_scheme = grDevices::rainbow
)
```

Hover over a point in the group on the left to see its iris row number
and species. Click a species in the legend to hide or restore that
group.

When custom tooltips carry the category information, you can hide the
legend:

``` r

embed_plotly(
  pca_iris$x,
  iris$Species,
  color_scheme = grDevices::rainbow,
  show_legend = FALSE,
  tooltip = paste("Species:", iris$Species)
)
```

Hover over a point in the group on the left to see its iris row number
and the custom label `Species: setosa`.

[`embed_plotly()`](https://jlmelville.github.io/vizier/reference/embed_plotly.md)
does not have the base renderer’s `top` or `sub` arguments. Its [API
reference](https://jlmelville.github.io/vizier/reference/embed_plotly.md)
documents Plotly-specific controls such as numeric clipping and
tooltips. Set `show_axes = FALSE` to hide both axes or
`NA_color = "grey"` to show missing values in grey.

For large scatter plots you can try WebGL in a compatible browser. For
example, wrap the first widget in
[`plotly::toWebGL()`](https://rdrr.io/pkg/plotly/man/toWebGL.html). With
straight edges in [incident
mode](https://jlmelville.github.io/vizier/articles/graph-overlays.md),
clicking a marker still selects its neighbors.

## Choose a different palette

Vizier accepts palette functions, custom vectors, built-in R palette
names, and the palette catalogue exposed by `paletteer`. The [Color
Schemes](https://jlmelville.github.io/vizier/articles/color-schemes.md)
article shows how to choose among them, keep category mappings stable,
reverse generated colors, and decide whether a discrete palette should
be sampled as continuous.
