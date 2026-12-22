#' Embedding Plot Using ggplot2
#'
#' Plots embedded coordinates with ggplot2 and returns an ordinary ggplot
#' object, so callers can add their own themes, annotations, guides, or other
#' ggplot layers.
#'
#' @inheritParams embed_plot
#' @param cex Point size, or a multiplier of the default 3.87 mm text size.
#' @return A ggplot object.
#' @details
#' This is a small ggplot2 renderer for the same resolved coordinates and color
#' semantics as [embed_plot()]. It uses native ggplot2 discrete, continuous,
#' and identity scales. ggplot2 is an optional dependency and must be installed
#' to use this function.
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' pca_iris <- stats::prcomp(iris[, -5], retx = TRUE, rank. = 2)
#' embed_ggplot(pca_iris$x, iris$Species, title = "iris PCA")
embed_ggplot <- function(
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
) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop(
      "Package \"ggplot2\" must be installed to use embed_ggplot().",
      call. = FALSE
    )
  }

  validate_logical_scalar(equal_axes, "'equal_axes'")
  validate_logical_scalar(fixed_aspect, "'fixed_aspect'")
  validate_logical_scalar(pc_axes, "'pc_axes'")
  validate_logical_scalar(show_axes, "'show_axes'")
  validate_cex(cex)
  coord_res <- prepare_coords(
    coords,
    pc_axes = pc_axes,
    xlim = xlim,
    ylim = ylim,
    equal_axes = equal_axes,
    fixed_aspect = fixed_aspect
  )
  coords <- coord_res$coords
  n <- nrow(coords)
  if (!is.null(text)) {
    text <- recycle_input(text, n, "'text'")
  }
  color_res <- resolve_colors(
    x = x,
    colors = colors,
    n = n,
    color_scheme = color_scheme,
    num_colors = num_colors,
    limits = limits,
    top = top,
    alpha_scale = alpha_scale,
    NA_color = NA_color,
    rev = rev,
    verbose = verbose,
    map_colors = FALSE
  )

  rows <- which(color_res$keep)
  data <- data.frame(
    x = coords[rows, 1],
    y = coords[rows, 2],
    stringsAsFactors = FALSE
  )
  if (!is.null(text)) {
    data$label <- text[rows]
  }

  if (color_res$kind == "discrete") {
    data$color <- factor(
      as.character(color_res$labels[rows]),
      levels = names(color_res$palette)
    )
    color_scale <- ggplot2::scale_color_manual(
      values = scale_color_alpha(color_res$palette, alpha_scale),
      na.value = scale_color_alpha(NA_color, alpha_scale)
    )
  } else if (color_res$kind == "continuous") {
    data$color <- color_res$mapped_values[rows]
    color_scale <- ggplot2::scale_color_gradientn(
      colors = rep(
        scale_color_alpha(color_res$palette, alpha_scale),
        length.out = max(2, length(color_res$palette))
      ),
      limits = color_res$limits,
      na.value = scale_color_alpha(NA_color, alpha_scale)
    )
  } else {
    data$color <- scale_color_alpha(color_res$colors[rows], alpha_scale)
    color_scale <- ggplot2::scale_color_identity(guide = "none")
  }

  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data[["x"]],
      y = .data[["y"]],
      color = .data[["color"]]
    )
  )
  overlay <- resolve_overlay(overlays, coords, color_res$keep, pc_axes)
  if (!is.null(overlay$paths)) {
    overlay$paths$alpha <- rep(overlay$alpha, each = overlay$samples)
    p <- p +
      ggplot2::geom_path(
        data = overlay$paths,
        mapping = ggplot2::aes(
          x = .data[["x"]],
          y = .data[["y"]],
          group = .data[["edge_id"]],
          alpha = I(.data[["alpha"]])
        ),
        inherit.aes = FALSE,
        show.legend = FALSE,
        colour = "#404040",
        linewidth = 0.3
      )
  } else if (!is.null(overlay$pairs)) {
    p <- p +
      ggplot2::geom_segment(
        data = overlay_segments(overlay$pairs, coords),
        mapping = ggplot2::aes(
          x = .data[["x"]],
          y = .data[["y"]],
          xend = .data[["xend"]],
          yend = .data[["yend"]]
        ),
        inherit.aes = FALSE,
        show.legend = FALSE,
        colour = "#40404040",
        linewidth = 0.3
      )
  }
  if (is.null(text)) {
    p <- p + ggplot2::geom_point(size = cex, na.rm = TRUE)
  } else {
    p <- p +
      ggplot2::geom_text(
        ggplot2::aes(label = .data[["label"]]),
        size = 3.87 * cex,
        na.rm = TRUE
      )
  }
  p <- p +
    color_scale +
    ggplot2::labs(
      title = title,
      subtitle = sub,
      colour = NULL,
      x = if (show_axes) "X" else NULL,
      y = if (show_axes) "Y" else NULL
    )
  if (coord_res$fixed_aspect) {
    p <- p +
      ggplot2::coord_fixed(
        ratio = 1,
        xlim = coord_res$xlim,
        ylim = coord_res$ylim
      )
  } else {
    p <- p +
      ggplot2::coord_cartesian(
        xlim = coord_res$xlim,
        ylim = coord_res$ylim
      )
  }
  if (!show_axes) {
    p <- p +
      ggplot2::theme(
        axis.text = ggplot2::element_blank(),
        axis.title = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank()
      )
  }
  p
}

# Keep missing colors missing and preserve names for manual scale lookup.
scale_color_alpha <- function(colors, alpha_scale) {
  if (is.null(colors)) {
    return(NA_character_)
  }
  if (alpha_scale == 1) {
    return(colors)
  }
  present <- !is.na(colors)
  colors[present] <- grDevices::adjustcolor(
    colors[present],
    alpha.f = alpha_scale
  )
  colors
}
