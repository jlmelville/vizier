# Embedding Plot Using the JavaScript Library Plotly

Plots the embedded coordinates, with each point colored by a specified
color, using Plotly.

## Usage

``` r
embed_plotly(
  coords,
  x = NULL,
  colors = NULL,
  color_scheme = NULL,
  num_colors = 15,
  alpha_scale = 1,
  limits = NULL,
  clip_limit_values = TRUE,
  title = NULL,
  show_legend = TRUE,
  cex = 1,
  text = NULL,
  tooltip = NULL,
  equal_axes = FALSE,
  pc_axes = FALSE,
  xlim = NULL,
  ylim = NULL,
  rev = FALSE,
  verbose = FALSE,
  fixed_aspect = FALSE,
  overlays = NULL,
  show_axes = TRUE,
  NA_color = NULL,
  overlay_mode = "all"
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

- clip_limit_values:

  If `TRUE` (the default) and `limits` is provided, then any value that
  lies outside the `limits` is clipped to the limiting values. If
  `tooltip = NULL` then the original values will be preserved in the
  tooltip. If `clip_limit_values = FALSE`, then values outside the
  `limits` will be hidden even when `NA_color` is set.

- title:

  Title for the plot.

- show_legend:

  Show a categorical legend or numeric marker colorbar.

- cex:

  Size multiplier for points (6 pixels) or text (12 pixels).

- text:

  Vector of label text to display instead of a point, including for
  numeric color scales. If the labels are long or the data set is large,
  this is unlikely to be very legible, but is occasionally useful.

- tooltip:

  Vector of tooltip text, to be displayed when a point is hovered over.
  Without it, hover text uses `text`, then resolved labels, and always
  retains the original row-number prefix. Explicit colors alone are not
  used as hover labels.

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

  Optional edge table from
  [`embed_edges()`](https://jlmelville.github.io/vizier/reference/embed_edges.md)
  or a data frame with original row IDs in `from` and `to`. A table
  draws all its pairs. For a bundled overview, use
  [`prepare_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md).
  Set `alpha_bins` with
  [`restyle_overlay()`](https://jlmelville.github.io/vizier/reference/prepare_overlay.md)
  to bound the number of edge traces.

- show_axes:

  If `TRUE`, the axes, axis labels (and frame) are displayed.

- NA_color:

  Single color to use for `NA` values, which can arise if using a factor
  column for `x` (or if any item in `colors` is `NA`). By default, these
  points won't be displayed.

- overlay_mode:

  Use `"all"` to draw the graph or `"incident"` with a straight edge
  table to start with points only. Click a point or text label to show
  its incoming and outgoing edges. Each click replaces the previous
  neighborhood. Clicking an isolated point clears the lines. Reciprocal
  pairs draw once. The standalone widget carries the adjacency index and
  endpoint coordinates.

## Value

A Plotly widget.

## Details

Printing the widget displays the plot in a web browser or the RStudio
Viewer pane.

More information on plotly is available at its website,
<https://plotly.com/r/>.

See
[`embed_plot()`](https://jlmelville.github.io/vizier/reference/embed_plot.md)
for color selection and palette options. Numeric markers use an
interpolated scale and an optional colorbar. Numeric text uses the
palette colors directly without a colorbar. By default, missing colors
hide points and labels while retaining the coordinate extent and graph
edges. Use `NA_color` to display those points or labels in a replacement
color.

To try WebGL for a large scatter plot, pass the widget to
[`plotly::toWebGL()`](https://rdrr.io/pkg/plotly/man/toWebGL.html). For
example, `plotly::toWebGL(embed_plotly(xy, x))` converts the marker
traces. This requires browser support for WebGL.

## Examples

``` r
if (FALSE) { # interactive()
# Embed with PCA
pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)

# Load the plotly package
library("plotly")

# Visualize the resulting embedding, colored by iris species, using the
# rainbow color scheme
embed_plotly(pca_iris$x, iris$Species,
  color_scheme = rainbow,
  title = "iris PCA"
)

# topo.colors scheme
embed_plotly(pca_iris$x, iris$Species, color_scheme = topo.colors)

# Pass in data frame and it will use the last (in this case, only) factor
# column it finds
embed_plotly(pca_iris$x, iris)

# Don't have to see a legend if the tooltips will do
embed_plotly(pca_iris$x, iris, show_legend = FALSE)

# Custom tooltips
embed_plotly(pca_iris$x, iris, tooltip = paste("Species:", iris$Species))

# Use the "Dark2" RColorBrewer scheme
embed_plotly(pca_iris$x, iris, color_scheme = "RColorBrewer::Dark2")

# Can plot the category names instead of points, but looks bad if they're
# long (or the dataset is large)
embed_plotly(pca_iris$x, iris$Species, cex = 0.5, text = iris$Species)

# Visualize numeric value (petal length) as a color
embed_plotly(pca_iris$x, iris$Petal.Length, color_scheme = "RColorBrewer::Blues")

# Can force axes to be equal size to stop cluster being distorted in one
# direction
embed_plotly(pca_iris$x, iris$Petal.Length,
  color_scheme = "RColorBrewer::Blues",
  equal_axes = TRUE
)
}
```
