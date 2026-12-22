# Color Schemes

Choose a color scheme according to what color means in the plot.
Categories need distinct colors that remain easy to tell apart. Numeric
values need an ordered progression whose intermediate colors also have
meaning.

The examples use the same iris PCA as the [Getting
Started](https://jlmelville.github.io/vizier/articles/getting-started.md)
article:

``` r

library(vizier)

pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
```

## Choose categorical or continuous behavior

Vizier derives the mapping behavior from the value supplied as `x`:

- Factors and character vectors supply categories, including labels like
  `"1"` and `"9"`. If every observed value is a color name or hex code,
  Vizier uses those colors directly. A named `color_scheme` on a
  directly supplied vector makes even `"red"` and `"blue"` category
  labels. Empty labels count as missing.
- A logical vector assigns the first color to `FALSE` and the second to
  `TRUE`.
- A numeric vector is continuous. Values are mapped across a color ramp,
  so an ordered palette is usually the right choice. `num_colors` sets
  the palette size. Base graphics and Plotly text use the resulting
  swatches. ggplot2 and Plotly markers interpolate between them. Plotly
  text has no colorbar.
- `colors` supplies literal per-observation colors and bypasses palette
  mapping.

The default categorical palette moves the pale grey in Polychrome 36 to
the end so the second group is easier to see. Specify `"Polychrome 36"`
for the original order. HCL Dynamic is the fallback. Numeric values
default to a sequential HCL Viridis palette.

## Specify a palette

The `color_scheme` argument accepts:

- A function that takes an integer `n` and returns `n` colors, such as
  [`grDevices::rainbow`](https://rdrr.io/r/grDevices/palettes.html).
- An unnamed vector of at least two colors, used as a positional
  palette.
- A fully named vector, used as a category-to-color mapping.
- A `paletteer` name in `"package::palette"` form, optionally followed
  by a type override such as `::c` or `::continuous`.
- The name of a built-in R palette, such as `"Okabe-Ito"` on R 4.0 or
  later.

### Palette functions

A palette function generates exactly the number of colors Vizier
requests. Set `legend = "topright"` to show which color
[`topo.colors()`](https://rdrr.io/r/grDevices/palettes.html) assigns to
each species.

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = grDevices::topo.colors,
  legend = "topright"
)
```

![An iris PCA scatterplot with a legend matching each species to its
color from
topo.colors.](color-schemes_files/figure-html/iris-topo-1.svg)

The legend shows the categories present in the data, in palette order.
If you plot a subset, unused factor levels keep their colors but drop
out of the legend. Missing labels don’t get an entry, even if you set
`NA_color`. Numeric scales, literal colors and colors assigned by row
have no category legend.

### Custom vectors and named mappings

An unnamed vector assigns colors by category position. Naming the same
vector locks each color to a category, which keeps the mapping stable
after reordering or subsetting. For more control over the legend, leave
`legend` unset and pass the named vector to
[`graphics::legend()`](https://rdrr.io/r/graphics/legend.html). Here
we’ll put the three species in a single row along the bottom.

``` r

custom_colors <- c("black", "red", "gray")
embed_plot(pca_iris$x, iris$Species, color_scheme = custom_colors)

species_colors <- c(
  setosa = "black",
  versicolor = "red",
  virginica = "gray"
)
embed_plot(pca_iris$x, iris$Species, color_scheme = species_colors)
graphics::legend(
  "bottom",
  horiz = TRUE,
  legend = names(species_colors),
  col = species_colors,
  pch = 20,
  bty = "n"
)
```

![Points and a legend show setosa in black, versicolor in red and
virginica in gray](color-schemes_files/figure-html/iris-custom-1.svg)

These calls assign the same colors to the full data. The second adds a
legend using the same named vector. Extra names are ignored and every
observed category must have a color.

If an unnamed vector has fewer colors than Vizier needs, Vizier
interpolates between its colors. That is appropriate only when the
vector represents a meaningful progression. Set `verbose = TRUE` to
report when interpolation is required.

### Built-in R palette names

On R 4.0 or later, pass any name returned by
[`grDevices::palette.pals()`](https://rdrr.io/r/grDevices/palette.html):

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = "Okabe-Ito"
)
```

![Iris species colored with the first three Okabe-Ito
colors](color-schemes_files/figure-html/iris-okabe-ito-1.svg)

### Paletteer names

[paletteer](https://github.com/EmilHvitfeldt/paletteer) provides a
common name for palettes from many R packages. Use `"package::palette"`,
for example:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = "RColorBrewer::Dark2"
)
```

![Iris species colored with the RColorBrewer Dark2
palette](color-schemes_files/figure-html/iris-cb-1.svg)

Vizier looks up whether paletteer classifies the selected palette as
continuous, fixed-width discrete, or dynamic and calls the corresponding
paletteer generator. It does not collapse those types into one behavior.

## Reverse generated colors

Set `rev = TRUE` to reverse a generated palette before Vizier maps it to
categories or numeric values:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = turbo
)
```

![Iris PCA scatterplot with the left cluster dark purple, the middle
cluster yellow-green, and the right cluster dark
red.](color-schemes_files/figure-html/iris-turbo-1.svg)

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = turbo,
  rev = TRUE
)
```

![The same iris PCA with the turbo colors reversed. The left cluster is
dark red, the middle yellow-green, and the right dark
purple.](color-schemes_files/figure-html/iris-turbo-rev-1.svg)

Reversal also applies to named category mappings, while preserving their
names. It does not reorder literal per-row colors supplied through
`colors`.

## Sample a discrete palette across its full extent

For categories, requesting three colors from a fixed-width discrete
palette takes its first three colors. Appending `::c` or `::continuous`
tells paletteer to treat that palette as continuous and sample across
its full extent instead. Numeric scales already sample the full range of
a longer fixed palette. Use `::d` or `::discrete` to take just the first
colors instead.

This choice is useful only when the order and intermediate colors have a
meaningful progression.

### A qualitative palette: Dark2

The full `RColorBrewer::Dark2` palette contains unrelated qualitative
colors:

``` r

swatch(paletteer::paletteer_d("RColorBrewer::Dark2"))
```

![Eight distinct qualitative colors in the RColorBrewer Dark2
palette](color-schemes_files/figure-html/dark2-swatch-1.svg)

The default discrete behavior uses the first three colors:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = "RColorBrewer::Dark2",
  cex = 2,
  title = "RColorBrewer Dark2"
)
```

![Iris PCA scatterplot using the first three Dark2 colors. The left
cluster is teal, the middle orange, and the right
purple.](color-schemes_files/figure-html/dark2-1.svg)

Forcing continuous sampling uses the two ends of the palette and
synthesizes a middle color between them:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = "RColorBrewer::Dark2::c",
  cex = 2,
  title = "RColorBrewer Dark2 (continuous)"
)
```

![Dark2 sampled as a continuous scale, with a brown middle cluster close
to the gray cluster](color-schemes_files/figure-html/dark2c-1.svg)

The synthesized brown looks similar to the gray endpoint. Use the
discrete colors for this qualitative palette.

### An ordered palette: jcolors rainbow

The `jcolors::rainbow` palette has a visible red-to-purple order:

``` r

swatch(paletteer::paletteer_d("jcolors::rainbow"))
```

![Nine ordered colors progressing from red through green and blue to
purple](color-schemes_files/figure-html/rainbow-swatch-1.svg)

Default discrete behavior again uses the first three colors, so all
three iris species stay near the red-to-green end:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = "jcolors::rainbow",
  cex = 2,
  title = "jcolors rainbow"
)
```

![Iris PCA scatterplot using the first three rainbow colors. The left
cluster is red, the middle orange, and the right
yellow-green.](color-schemes_files/figure-html/jcrainbow-1.svg)

The continuous override spreads three samples across the entire ordered
palette:

``` r

embed_plot(
  pca_iris$x,
  iris$Species,
  color_scheme = "jcolors::rainbow::c",
  cex = 2,
  title = "jcolors rainbow (continuous)"
)
```

![Iris species colored from the red, light blue and purple regions of
the full rainbow
palette](color-schemes_files/figure-html/jcrainbowc-1.svg)

Here, sampling the full extent preserves the palette’s intended order
and makes better use of its range. For unordered qualitative palettes,
keep the default discrete behavior.
