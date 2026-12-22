#' Embedding Plot
#'
#' Plots the embedded coordinates, with each point colored by a specified
#' color.
#'
#' @details
#' Use `colors` to specify literal colors. Otherwise, a numeric `x` uses a
#' continuous scale. Factor and character vectors supply categories, including
#' numeric labels such as `"1"` and `"9"`. If all observed values are R color
#' names or hex codes, they supply literal colors instead. To treat color
#' names as labels, pass the vector directly with a fully named `color_scheme`.
#' Empty category labels are treated as missing. Logical vectors use
#' the categories `FALSE` and `TRUE`, in that order, even in a subset.
#'
#' For a data frame, Vizier looks first for a column of literal colors, then
#' a factor with observed values, then a character column with at least two
#' distinct observed values and at least one repeat. Within each type the
#' last suitable column wins. If none qualifies, Vizier warns and colors by
#' row. To color by a numeric column, supply it directly, e.g. `iris$Petal.Length`.
#'
#' The `color_scheme` parameter can be one of:
#'
#' - A palette function that takes an integer `n` and returns exactly `n` colors,
#'   e.g. [grDevices::rainbow()]. For some other applicable functions, see the
#'   `Palettes` help page in the `grDevices` package (e.g. by running the
#'   `?rainbow` command).
#' - A vector of colors making up a custom palette of your own devising, e.g.
#'   `c("red", "green", "blue")`. There must be at least two colors in the list.
#' - The name of a color scheme provided by the
#'   [paletteer](https://cran.r-project.org/package=paletteer) package, in the
#'   form `"package::palette"`. Some examples include
#'   `"dutchmasters::milkmaid"`, `"cartography::green.pal"`,
#'   `"viridis::inferno"` and `"RColorBrewer::Dark2"`. If more colors are
#'   required than supported by the color scheme, interpolation will be used to
#'   create the required number of colors.
#' - The name of a pre-defined R palette, if you are running R 4.0 or later.
#'   Some examples include `"Okabe-Ito"`, `"Tableau 10"` and `"Alphabet"`. See
#'   [grDevices::palette.pals()] for the list of possible names. Note that this
#'   function is not available prior to R 4.0. For more details, see
#'   <https://developer.r-project.org/Blog/public/2019/11/21/a-new-palette-for-r/index.html>.
#'
#' Numeric vectors default to HCL Viridis. When a fixed palette has more
#' colors than requested, numeric scales sample its full range. Categories
#' and row colors take the first colors. A request for one color takes the
#' first. For a discrete paletteer name, append `::d` to take the first
#' colors or `::c` to sample the full range.
#'
#' Categories and row colors use Polychrome 36 with the pale grey moved
#' to the end for visibility. Specify `color_scheme = "Polychrome 36"` for
#' R's original order. HCL Dynamic is the fallback for more than 36 colors
#' or when Polychrome 36 is unavailable.
#'
#' A fully named `color_scheme` vector maps observed categories by name.
#' Extra entries are ignored and missing entries are an error. `rev = TRUE`
#' reverses generated palettes or continuous scales before mapping them to rows,
#' but does not reorder explicit per-observation colors.
#'
#' If you just want one color for all points, then you can pass a single color
#' to the `colors` argument, e.g. `colors = "blue"`.
#'
#' @param coords Numeric matrix or data frame with two columns and one row
#'   per observation, or a list containing it as `coords`.
#' @param x A numeric, logical, factor or character vector, or a data frame.
#'   Omit to color by row. Ignored if `colors` is provided.
#' @param colors A single color or one color per observation.
#' @param color_scheme A palette name, function, or color vector as described
#'   in [embed_plot()]. Ignored if `colors` is specified.
#' @param alpha_scale Scale the opacity alpha of the colors, between 0 and 1.
#'   Useful for increasing the transparency of points, especially with large
#'   plots with lots of overlap.
#' @param num_colors Palette size for a numeric `x`. Use `NULL` for
#'   `length(x)`. Base graphics uses these colors directly. Continuous ggplot2
#'   scales and Plotly markers interpolate between them.
#' @param limits The range that the colors should map over when mapping from a
#'  numeric vector. If not specified, then the range of `x`. This is useful
#'  if there is some external absolute scale that should be used. Ignored if
#'  `x` is not a numeric vector.
#' @param top If not `NULL`, only this many finite values from a directly
#'   supplied numeric `x` are displayed. Values are selected in decreasing order
#'   with existing row order breaking ties. Base graphics frames all rows,
#'   while ggplot2 frames the selected rows. Set `xlim` and `ylim` for a
#'   common view.
#' @param cex Size multiplier for points or text.
#' @param text Vector of label text to display instead of a point. If the labels
#'  are long or the data set is large, this is unlikely to be very legible, but
#'  is occasionally useful.
#' @param title Title for the plot.
#' @param sub Subtitle for the plot. Appears below the title.
#' @param equal_axes If `TRUE`, use a common coordinate range and equal physical
#'   units on the X and Y axes.
#' @param pc_axes If `TRUE`, the `coords` are replaced by the first
#'   two (unscaled) principal components, which should have the effect of
#'   rotating the data (with a potential reflection) so the main variance aligns
#'   along the X-axis. Should not have any other scaling effect.
#' @param xlim Vector of two numeric values to give the numeric extent of the
#'   X-axis after any PCA rotation. Ignored if `equal_axes = TRUE`.
#' @param ylim Vector of two numeric values to give the numeric extent of the
#'   Y-axis after any PCA rotation. Ignored if `equal_axes = TRUE`.
#' @param show_axes If `TRUE`, the axes, axis labels (and frame) are
#'   displayed.
#' @param NA_color Single color to use for `NA` values, which can arise if using
#'   a factor column for `x` (or if any item in `colors` is `NA`). By default,
#'   these points won't be displayed.
#' @param rev Logical indicating whether generated palettes or continuous scales
#'   should be reversed. Explicit `colors` are unchanged.
#' @param verbose If `TRUE`, log messages to the console, mainly when
#'   searching for a suitable color column in a dataframe.
#' @param fixed_aspect If `TRUE`, use equal physical units on the X and Y axes.
#'   With `equal_axes = FALSE`, supplied `xlim` and `ylim` are retained and
#'   omitted limits are determined separately for each axis. `equal_axes = TRUE`
#'   always uses a common coordinate range and equal physical units, regardless
#'   of `fixed_aspect`. Renderer padding and aspect constraints may expand the
#'   visible ranges.
#' @param overlays Optional edge data frame, for example from [embed_edges()].
#'   Integer-valued `from` and `to` columns index the original coordinate
#'   rows. Draw one subdued straight segment per distinct pair behind the
#'   points or text. Self-loops are omitted. Where `top` is available, both
#'   endpoints must be selected. For bundled paths, supply the
#'   reusable result of [prepare_overlay()].
#' @param pch A single point symbol or one symbol per observation, in the
#'   original coordinate row order. Use integer-valued numeric codes or single
#'   characters as in [graphics::points()]. `NA` and `""` omit points.
#'   Defaults to `20`. Ignored if `text` is provided.
#' @param legend Position of a categorical color legend, e.g. `"topright"`.
#'   Use a full position name from [graphics::legend()]. The default (`NULL`)
#'   leaves the legend off. Swatches show the observed categories in palette
#'   order for both points and text. Missing labels, unused levels, numeric
#'   scales, literal colors and colors assigned by row have no legend entries.
#' @return Draws the plot and returns `NULL` invisibly.
#' @export
#' @examples
#' # Embed with PCA
#' pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
#' # Visualize the resulting embedding, colored by iris species, using the
#' # rainbow color scheme
#' embed_plot(pca_iris$x, iris$Species,
#'   color_scheme = rainbow,
#'   title = "iris PCA", sub = "rainbow colors"
#' )
#'
#' # topo.colors scheme
#' embed_plot(pca_iris$x, iris$Species, color_scheme = topo.colors)
#'
#' # Pass in data frame and it will use the last (in this case, only) factor
#' # column it finds
#' embed_plot(pca_iris$x, iris, legend = "topright")
#'
#' # Use the "Dark2" RColorBrewer scheme
#' embed_plot(pca_iris$x, iris, color_scheme = "RColorBrewer::Dark2")
#'
#' # Can plot the category names instead of points, but looks bad if they're
#' # long (or the dataset is large)
#' embed_plot(pca_iris$x, iris$Species, cex = 0.5, text = iris$Species)
#'
#' # Visualize numeric value (petal length) as a color
#' embed_plot(pca_iris$x, iris$Petal.Length, color_scheme = "RColorBrewer::Blues")
#'
#' # Just show the points with the 10 longest petals
#' embed_plot(pca_iris$x, iris$Petal.Length, color_scheme = "RColorBrewer::Blues", top = 10)
#'
#' # Can force axes to be equal size to stop clusters being distorted in one
#' # direction
#' embed_plot(pca_iris$x, iris$Petal.Length,
#'   color_scheme = "RColorBrewer::Blues",
#'   equal_axes = TRUE
#' )
#'
#' # Use supplied limits and equal physical units; use shapes
#' # as an additional category cue
#' embed_plot(pca_iris$x, iris$Species,
#'   xlim = c(-4, 4), ylim = c(-2, 2), fixed_aspect = TRUE,
#'   pch = c(16, 17, 15)[as.integer(iris$Species)]
#' )
embed_plot <- function(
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
  pch = 20,
  overlays = NULL,
  legend = NULL
) {
  validate_logical_scalar(show_axes, "'show_axes'")
  validate_cex(cex)
  if (!is.null(legend)) {
    validate_legend_position(legend)
  }
  coord_res <- prepare_coords(
    coords,
    pc_axes = pc_axes,
    xlim = xlim,
    ylim = ylim,
    equal_axes = equal_axes,
    fixed_aspect = fixed_aspect
  )
  coords <- coord_res$coords
  if (!is.null(text)) {
    text <- recycle_input(text, nrow(coords), "'text'")
  } else {
    validate_pch(pch)
    pch <- recycle_input(pch, nrow(coords), "'pch'")
  }

  color_res <- resolve_colors(
    x = x,
    colors = colors,
    n = nrow(coords),
    color_scheme = color_scheme,
    num_colors = num_colors,
    limits = limits,
    top = top,
    alpha_scale = alpha_scale,
    NA_color = NA_color,
    rev = rev,
    verbose = verbose
  )
  colors <- grDevices::adjustcolor(color_res$colors, alpha.f = alpha_scale)

  overlay <- resolve_overlay(overlays, coords, color_res$keep, pc_axes)

  if (show_axes) {
    xlab <- "X"
    ylab <- "Y"
    axes <- TRUE
    frame.plot <- TRUE
  } else {
    xlab <- ""
    ylab <- ""
    axes <- FALSE
    frame.plot <- FALSE
  }
  if (!is.null(text)) {
    graphics::plot(
      coords,
      type = "n",
      xlim = coord_res$xlim,
      ylim = coord_res$ylim,
      asp = if (coord_res$fixed_aspect) 1 else NA,
      xlab = xlab,
      ylab = ylab,
      main = title,
      axes = axes,
      frame.plot = frame.plot,
      panel.first = draw_base_overlay(overlay, coords)
    )
    graphics::text(coords, labels = text, cex = cex, col = colors)
  } else {
    graphics::plot(
      coords,
      pch = pch,
      cex = cex,
      col = colors,
      xlim = coord_res$xlim,
      ylim = coord_res$ylim,
      asp = if (coord_res$fixed_aspect) 1 else NA,
      xlab = xlab,
      ylab = ylab,
      main = title,
      axes = axes,
      frame.plot = frame.plot,
      panel.first = draw_base_overlay(overlay, coords)
    )
  }
  if (!is.null(sub)) {
    graphics::mtext(sub)
  }
  if (!is.null(legend) && color_res$kind == "discrete") {
    categories <- names(color_res$palette)
    graphics::legend(
      x = legend,
      legend = categories,
      fill = colors[match(categories, color_res$labels)],
      border = NA,
      bty = "n"
    )
  }
  invisible(NULL)
}

draw_base_overlay <- function(overlay, coords) {
  if (!is.null(overlay$paths)) {
    batches <- path_batches(overlay)
    alpha <- vapply(batches, `[[`, numeric(1), "alpha")
    colors <- grDevices::rgb(64 / 255, 64 / 255, 64 / 255, alpha)
    for (i in seq_along(batches)) {
      graphics::lines(batches[[i]]$x, batches[[i]]$y, col = colors[i])
    }
  } else if (!is.null(overlay$pairs)) {
    segments <- overlay_segments(overlay$pairs, coords)
    graphics::segments(
      segments$x,
      segments$y,
      segments$xend,
      segments$yend,
      col = "#40404040"
    )
  }
}

validate_legend_position <- function(legend) {
  positions <- c(
    "topleft",
    "top",
    "topright",
    "left",
    "center",
    "right",
    "bottomleft",
    "bottom",
    "bottomright"
  )
  if (
    !is.character(legend) ||
      length(legend) != 1L ||
      !is.null(dim(legend)) ||
      !legend %in% positions
  ) {
    stop(
      "'legend' must be NULL or a position such as \"topright\".",
      call. = FALSE
    )
  }
}

validate_pch <- function(pch) {
  if (is.logical(pch) && all(is.na(pch))) {
    return(invisible(NULL))
  }
  if (is.character(pch)) {
    valid <- all(is.na(pch) | nchar(pch) <= 1)
  } else if (is.numeric(pch) && !is.complex(pch)) {
    present <- pch[!is.na(pch)]
    valid <- all(
      is.finite(present) &
        present == trunc(present) &
        abs(present) <= .Machine$integer.max
    )
  } else {
    valid <- FALSE
  }
  if (!valid) {
    stop(
      "'pch' must contain integer symbol codes or single characters, with NA allowed.",
      call. = FALSE
    )
  }
}
