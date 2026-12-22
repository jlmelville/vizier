# Embedding Plot Using ggplot2

Plots embedded coordinates with ggplot2 and returns an ordinary ggplot
object, so callers can add their own themes, annotations, guides, or
other ggplot layers.

## Usage

``` r
embed_ggplot(
  coords,
  x = NULL,
  colors = NULL,
  color_scheme = NULL,
  num_colors = 15,
  alpha_scale = 1,
  limits = NULL,
  top = NULL,
  cex = 1,
  title = NULL,
  text = NULL,
  sub = NULL,
  equal_axes = FALSE,
  pc_axes = FALSE,
  xlim = NULL,
  ylim = NULL,
  show_axes = TRUE,
  NA_color = NULL,
  rev = FALSE,
  verbose = FALSE,
  fixed_aspect = FALSE,
  overlays = NULL
)
```

## Arguments

- coords:

  Numeric matrix or data frame with two columns and one row per
  observation, or a list containing it as `coords`.

- x:

  A numeric, logical, factor or character vector, or a data frame. Omit
  to color by row. Ignored if `colors` is provided.

- colors:

  A single color or one color per observation.

- color_scheme:

  A palette name, function, or color vector as described in
  [`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md).
  Ignored if `colors` is specified.

- num_colors:

  Palette size for a numeric `x`. Use `NULL` for `length(x)`. Base
  graphics uses these colors directly. Continuous ggplot2 scales and
  Plotly markers interpolate between them.

- alpha_scale:

  Scale the opacity alpha of the colors, between 0 and 1. Useful for
  increasing the transparency of points, especially with large plots
  with lots of overlap.

- limits:

  The range that the colors should map over when mapping from a numeric
  vector. If not specified, then the range of `x`. This is useful if
  there is some external absolute scale that should be used. Ignored if
  `x` is not a numeric vector.

- top:

  If not `NULL`, only this many finite values from a directly supplied
  numeric `x` are displayed. Values are selected in decreasing order
  with existing row order breaking ties. Base graphics frames all rows,
  while ggplot2 frames the selected rows. Set `xlim` and `ylim` for a
  common view.

- cex:

  Point size, or a multiplier of the default 3.87 mm text size.

- title:

  Title for the plot.

- text:

  Vector of label text to display instead of a point. If the labels are
  long or the data set is large, this is unlikely to be very legible,
  but is occasionally useful.

- sub:

  Subtitle for the plot. Appears below the title.

- equal_axes:

  If `TRUE`, use a common coordinate range and equal physical units on
  the X and Y axes.

- pc_axes:

  If `TRUE`, the `coords` are replaced by the first two (unscaled)
  principal components, which should have the effect of rotating the
  data (with a potential reflection) so the main variance aligns along
  the X-axis. Should not have any other scaling effect.

- xlim:

  Vector of two numeric values to give the numeric extent of the X-axis
  after any PCA rotation. Ignored if `equal_axes = TRUE`.

- ylim:

  Vector of two numeric values to give the numeric extent of the Y-axis
  after any PCA rotation. Ignored if `equal_axes = TRUE`.

- show_axes:

  If `TRUE`, the axes, axis labels (and frame) are displayed.

- NA_color:

  Single color to use for `NA` values, which can arise if using a factor
  column for `x` (or if any item in `colors` is `NA`). By default, these
  points won't be displayed.

- rev:

  Logical indicating whether generated palettes or continuous scales
  should be reversed. Explicit `colors` are unchanged.

- verbose:

  If `TRUE`, log messages to the console, mainly when searching for a
  suitable color column in a dataframe.

- fixed_aspect:

  If `TRUE`, use equal physical units on the X and Y axes. With
  `equal_axes = FALSE`, supplied `xlim` and `ylim` are retained and
  omitted limits are determined separately for each axis.
  `equal_axes = TRUE` always uses a common coordinate range and equal
  physical units, regardless of `fixed_aspect`. Renderer padding and
  aspect constraints may expand the visible ranges.

- overlays:

  Optional edge data frame, for example from
  [`embed_edges()`](https://jlmelville.github.io/vizier/reference/embed_edges.md).
  Integer-valued `from` and `to` columns index the original coordinate
  rows. Draw one subdued straight segment per distinct pair behind the
  points or text. Self-loops are omitted. Where `top` is available, both
  endpoints must be selected. For bundled paths, supply the reusable
  result of
  [`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md).

## Value

A ggplot object.

## Details

This is a small ggplot2 renderer for the same resolved coordinates and
color semantics as
[`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md).
It uses native ggplot2 discrete, continuous, and identity scales.
ggplot2 is an optional dependency and must be installed to use this
function.

## Examples

``` r
pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
embed_ggplot(pca_iris$x, iris$Species, title = "iris PCA")
```
