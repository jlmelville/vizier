# Color Palette with Specified Number of Colors
#
# Returns a palette with the specified size, based on an existing palette,
# color scheme name or color ramp function.
make_palette <- function(
  ncolors,
  color_scheme = NULL,
  verbose = FALSE,
  continuous = FALSE
) {
  if (is.null(color_scheme)) {
    palette <- make_polychrome_palette(ncolors)
  } else if (is.function(color_scheme)) {
    palette <- color_scheme(ncolors)
    if (length(palette) != ncolors) {
      stop(
        "'color_scheme' returned ",
        length(palette),
        " colors, expected ",
        ncolors,
        ".",
        call. = FALSE
      )
    }
  } else {
    palette <- palette_from_scheme(color_scheme, ncolors, continuous, verbose)
  }
  as.character(palette)
}

make_continuous_palette <- function(
  ncolors,
  color_scheme = NULL,
  verbose = FALSE
) {
  validate_num_colors(ncolors)
  if (is.null(color_scheme)) {
    return(grDevices::hcl.colors(ncolors, palette = "Viridis"))
  }
  make_palette(ncolors, color_scheme, verbose = verbose, continuous = TRUE)
}

validate_num_colors <- function(num_colors) {
  if (
    !is.numeric(num_colors) ||
      length(num_colors) != 1 ||
      is.na(num_colors) ||
      !is.finite(num_colors) ||
      num_colors < 1 ||
      num_colors > .Machine$integer.max ||
      num_colors != trunc(num_colors)
  ) {
    stop("'num_colors' must be a positive integer.", call. = FALSE)
  }
  invisible(as.integer(num_colors))
}

# something a bit like the Python package glasbey provides
# a categorical palette with easily distinguishable colors
make_polychrome_palette <- function(ncolors) {
  if (is_r_palette("Polychrome 36")) {
    polychrome36 <- grDevices::palette.colors(palette = "Polychrome 36")
    if (ncolors <= length(polychrome36)) {
      # The second swatch is nearly white on light backgrounds.
      ordered <- c(polychrome36[-2], polychrome36[2])
      return(unname(ordered[seq_len(ncolors)]))
    }
  }

  grDevices::hcl.colors(ncolors, palette = "Dynamic")
}

# Only numeric scales sample a shorter ramp across both ends. Categories
# and a single requested swatch keep the beginning of the palette.
size_palette <- function(palette, n, continuous, verbose) {
  if (
    n == length(palette) || (n < length(palette) && (!continuous || n == 1))
  ) {
    return(palette[seq_len(n)])
  }
  if (verbose) {
    message("Interpolating palette for ", n, " colors from ", length(palette))
  }
  grDevices::colorRampPalette(palette, alpha = TRUE)(n)
}

palette_from_scheme <- function(name, n, continuous, verbose) {
  if (length(name) > 1) {
    return(size_palette(name, n, continuous, verbose))
  }

  type <- NULL
  if (is_r_palette(name)) {
    palette <- grDevices::palette.colors(palette = name)
    return(size_palette(palette, n, continuous, verbose))
  }
  split_res <- unlist(strsplit(name, "::"))
  if (length(split_res) < 2 || length(split_res) > 3) {
    if (is_color_column(name)) {
      stop(
        "A custom palette needs at least two colors. For one color, use colors = ",
        encodeString(name, quote = '"'),
        ".",
        call. = FALSE
      )
    }
    stop(
      "Bad palette name '",
      name,
      "'. Use <package>::<palette>[::<d|c>].",
      call. = FALSE
    )
  }

  package_name <- split_res[1]
  palette_name <- split_res[2]
  if (length(split_res) == 3) {
    type <- switch(
      tolower(split_res[3]),
      "c" = "continuous",
      "continuous" = "continuous",
      "d" = "discrete",
      "discrete" = "discrete",
      stop(
        "Palette type must be one of 'c', 'continuous', 'd', or 'discrete'",
        call. = FALSE
      )
    )
  }

  palettes <- paletteer_everything()
  available <- palettes[palettes$package == package_name, ]
  if (!nrow(available)) {
    stop("Unknown package '", package_name, "'")
  }
  pal <- available[available$palette == palette_name, ]
  if (!nrow(pal)) {
    stop(
      "Unknown palette '",
      palette_name,
      "' for package '",
      package_name,
      "'"
    )
  }
  key <- paste0(package_name, "::", palette_name)
  if (pal$type == "d" && is.null(type)) {
    return(size_palette(paletteer::paletteer_d(key), n, continuous, verbose))
  }
  # Explicit overrides and dynamic palettes choose their own swatches.
  count <- min(n, pal$length)
  palette <- switch(
    pal$type,
    c = paletteer::paletteer_c(key, count),
    d = paletteer::paletteer_d(key, count, type = type),
    dynamic = paletteer::paletteer_dynamic(key, count)
  )
  size_palette(palette, n, FALSE, verbose)
}

is_r_palette <- function(name) {
  exists("palette.pals", envir = asNamespace("grDevices"), inherits = FALSE) &&
    name %in% grDevices::palette.pals()
}

# Stuff all paletteer name data frames into one uniform frame
# containing package, palette and length.
# continuous palettes are considered to have an infinite length
paletteer_everything <- function() {
  all_packages <- c(
    paletteer::palettes_c_names$package,
    paletteer::palettes_d_names$package,
    paletteer::palettes_dynamic_names$package
  )
  all_palettes <- c(
    paletteer::palettes_c_names$palette,
    paletteer::palettes_d_names$palette,
    paletteer::palettes_dynamic_names$palette
  )
  all_lengths <- c(
    rep(Inf, nrow(paletteer::palettes_c_names)),
    paletteer::palettes_d_names$length,
    paletteer::palettes_dynamic_names$length
  )
  all_types <- c(
    rep("c", nrow(paletteer::palettes_c_names)),
    rep("d", nrow(paletteer::palettes_d_names)),
    rep("dynamic", nrow(paletteer::palettes_dynamic_names))
  )

  data.frame(
    package = all_packages,
    palette = all_palettes,
    length = all_lengths,
    type = all_types
  )
}
