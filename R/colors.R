# Resolve every color-related public input once so renderers do not make their
# own classification, palette, reversal, or selection decisions.
resolve_colors <- function(
  x,
  colors,
  n,
  color_scheme = NULL,
  num_colors = 15,
  limits = NULL,
  top = NULL,
  alpha_scale = 1,
  NA_color = NULL,
  rev = FALSE,
  verbose = FALSE,
  clip_limit_values = TRUE,
  map_colors = TRUE
) {
  validate_alpha_scale(alpha_scale)
  if (
    !is.null(NA_color) &&
      (length(NA_color) != 1L ||
        !is.atomic(NA_color) ||
        !is.null(dim(NA_color)))
  ) {
    stop("'NA_color' must be a single color or NULL.", call. = FALSE)
  }
  validate_logical_scalar(rev, "'rev'")
  validate_logical_scalar(clip_limit_values, "'clip_limit_values'")
  validate_logical_scalar(verbose, "'verbose'")
  if (
    !is.null(top) &&
      (!is.null(colors) || is.data.frame(x) || !is.numeric(x))
  ) {
    stop("'top' is only supported for a numeric 'x' vector.", call. = FALSE)
  }

  source <- if (is.null(colors)) {
    resolve_color_source(x, n, color_scheme)
  } else {
    list(kind = "identity", values = recycle_input(colors, n, "'colors'"))
  }
  if (verbose) {
    if (!is.null(source$column)) {
      message(
        "Using column ",
        source$column,
        " (",
        names(x)[source$column],
        ") for ",
        if (source$kind == "identity") "literal colors" else "categories",
        "."
      )
    } else if (source$kind == "row") {
      message("Assigning one color per row.")
    }
    if (source$kind == "identity" && !is.null(color_scheme)) {
      message("Using supplied colors, ignoring 'color_scheme'.")
    }
  }
  if (source$kind == "identity") {
    values <- source$values
    if (is.factor(values)) {
      values <- as.character(values)
    }
    if (is.character(values)) {
      values[values == ""] <- NA_character_
    }
    return(color_spec(
      kind = "identity",
      colors = replace_na_color(values, NA_color),
      keep = rep(TRUE, n)
    ))
  }

  if (source$kind == "row") {
    palette <- make_palette(n, color_scheme, verbose = verbose)
    if (rev) {
      palette <- rev(palette)
    }
    return(color_spec(
      kind = "row",
      colors = replace_na_color(palette, NA_color),
      palette = palette,
      keep = rep(TRUE, n)
    ))
  }

  if (source$kind == "discrete") {
    labels <- source$values
    if (is.factor(labels)) {
      levels(labels)[levels(labels) == ""] <- NA_character_
    } else {
      labels[labels == ""] <- NA_character_
    }
    category_names <- category_levels(labels)
    observed <- category_names[category_names %in% as.character(labels)]
    if (!length(observed)) {
      return(color_spec(
        kind = "identity",
        colors = replace_na_color(rep(NA_character_, n), NA_color),
        keep = rep(TRUE, n)
      ))
    }
    palette <- categorical_palette(
      category_names,
      observed,
      color_scheme = color_scheme,
      rev = rev,
      verbose = verbose
    )
    palette <- palette[observed]
    mapped <- if (map_colors) unname(palette[as.character(labels)]) else NULL
    return(color_spec(
      kind = "discrete",
      values = labels,
      colors = replace_na_color(mapped, NA_color),
      palette = palette,
      keep = rep(TRUE, n),
      labels = labels
    ))
  }

  if (is.null(num_colors)) {
    num_colors <- length(source$values)
  }
  values <- source$values
  finite <- is.finite(values)
  if (!is.null(top)) {
    validate_top(top, sum(finite))
    keep <- rep(FALSE, n)
    selected <- order(values[finite], decreasing = TRUE, method = "radix")
    keep[which(finite)[selected[seq_len(top)]]] <- TRUE
  } else {
    keep <- rep(TRUE, n)
  }

  color_limits <- numeric_color_limits(values, limits)
  mapped_values <- values
  if (!is.null(color_limits)) {
    outside <- finite & (values < color_limits[1] | values > color_limits[2])
    if (clip_limit_values) {
      mapped_values[outside & values < color_limits[1]] <- color_limits[1]
      mapped_values[outside & values > color_limits[2]] <- color_limits[2]
    } else {
      mapped_values[outside] <- NA_real_
    }
  }
  mapped_values[!is.finite(mapped_values)] <- NA_real_
  palette <- make_continuous_palette(
    num_colors,
    color_scheme,
    verbose = verbose
  )
  if (rev) {
    palette <- rev(palette)
  }
  mapped <- NULL
  if (map_colors) {
    mapped <- numeric_to_colors(mapped_values, palette, limits = color_limits)
    mapped[!keep] <- NA_character_
    if (!is.null(NA_color)) {
      mapped[is.na(mapped) & keep] <- NA_color
    }
  }
  color_spec(
    kind = "continuous",
    values = values,
    colors = mapped,
    palette = palette,
    limits = color_limits,
    keep = keep,
    missing = !finite,
    mapped_values = mapped_values,
    labels = values
  )
}

color_spec <- function(
  kind,
  colors,
  values = NULL,
  palette = NULL,
  limits = NULL,
  keep,
  missing = rep(FALSE, length(colors)),
  mapped_values = NULL,
  labels = NULL
) {
  list(
    kind = kind,
    values = values,
    colors = colors,
    palette = palette,
    limits = limits,
    keep = keep,
    missing = missing,
    mapped_values = mapped_values,
    labels = labels
  )
}

resolve_color_source <- function(x, n, color_scheme) {
  if (is.null(x)) {
    return(list(kind = "row"))
  }
  if (is.data.frame(x)) {
    if (nrow(x) != n) {
      stop("'x' data frame must have one row per coordinate.", call. = FALSE)
    }
    # Search by position so duplicate column names remain unambiguous.
    group <- NULL
    for (i in rev(seq_along(x))) {
      values <- x[[i]]
      if (
        (!is.factor(values) && !is.character(values)) || !is.null(dim(values))
      ) {
        next
      }
      observed <- observed_labels(values)
      if (!length(observed)) {
        next
      }
      if (is_color_column(observed)) {
        return(list(kind = "identity", values = values, column = i))
      }
      if (is.factor(values)) {
        if (is.null(group) || !is.factor(x[[group]])) {
          group <- i
        }
      } else if (
        is.null(group) &&
          anyDuplicated(observed) &&
          length(unique(observed)) > 1L
      ) {
        group <- i
      }
    }
    if (!is.null(group)) {
      return(list(kind = "discrete", values = x[[group]], column = group))
    }
    warning(
      "No suitable color column in 'x'. Coloring by row. ",
      "Pass a column directly to color by its values.",
      call. = FALSE
    )
    return(list(kind = "row"))
  }
  if (length(x) != n) {
    stop("'x' must have one value per coordinate.", call. = FALSE)
  }
  if (is.logical(x) && is.null(dim(x))) {
    return(list(kind = "discrete", values = factor(x, levels = c(FALSE, TRUE))))
  }
  if (is.numeric(x)) {
    return(list(kind = "continuous", values = x))
  }
  if (is.factor(x) || is.character(x)) {
    if (is.null(names(color_scheme)) && is_color_column(observed_labels(x))) {
      return(list(kind = "identity", values = x))
    }
    return(list(kind = "discrete", values = x))
  }
  stop(
    "'x' must be a numeric, logical, factor or character vector, or a data frame.",
    call. = FALSE
  )
}

observed_labels <- function(x) {
  labels <- as.character(x)
  labels[!is.na(labels) & nzchar(labels)]
}

category_levels <- function(x) {
  if (is.factor(x)) {
    return(levels(x))
  }
  levels(as.factor(x))
}

categorical_palette <- function(
  category_names,
  observed,
  color_scheme,
  rev,
  verbose
) {
  if (is_named_palette(color_scheme)) {
    palette <- color_scheme[observed]
    if (anyNA(palette)) {
      missing <- observed[is.na(palette)]
      stop(
        "Named 'color_scheme' is missing observed categories: ",
        paste(missing, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  } else {
    palette <- make_palette(
      length(category_names),
      color_scheme,
      verbose = verbose
    )
    names(palette) <- category_names
  }
  if (rev) {
    palette[] <- rev(unname(palette))
  }
  palette
}

is_named_palette <- function(color_scheme) {
  if (is.null(color_scheme) || is.function(color_scheme)) {
    return(FALSE)
  }
  palette_names <- names(color_scheme)
  if (is.null(palette_names)) {
    return(FALSE)
  }
  if (
    anyNA(palette_names) ||
      any(palette_names == "") ||
      anyDuplicated(palette_names)
  ) {
    stop(
      "'color_scheme' names must be complete, unique, and non-empty.",
      call. = FALSE
    )
  }
  TRUE
}

replace_na_color <- function(colors, NA_color) {
  if (!is.null(NA_color)) {
    colors[is.na(colors)] <- NA_color
  }
  colors
}

recycle_input <- function(x, n, name) {
  if (length(x) != 1 && length(x) != n) {
    stop(
      name,
      " must have length 1 or one value per coordinate.",
      call. = FALSE
    )
  }
  rep(x, length.out = n)
}

validate_alpha_scale <- function(alpha_scale) {
  if (
    !is.numeric(alpha_scale) ||
      length(alpha_scale) != 1 ||
      is.na(alpha_scale) ||
      !is.finite(alpha_scale) ||
      alpha_scale < 0 ||
      alpha_scale > 1
  ) {
    stop("'alpha_scale' must be a finite number in [0, 1].", call. = FALSE)
  }
}

validate_logical_scalar <- function(x, name) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop(name, " must be a single non-missing logical value.", call. = FALSE)
  }
}

validate_top <- function(top, n_finite) {
  if (
    !is.numeric(top) ||
      length(top) != 1 ||
      is.na(top) ||
      !is.finite(top) ||
      top < 1 ||
      top > .Machine$integer.max ||
      top != trunc(top) ||
      top > n_finite
  ) {
    stop(
      "'top' must be a positive integer no greater than the number of finite values.",
      call. = FALSE
    )
  }
}

numeric_color_limits <- function(x, limits) {
  if (!is.null(limits)) {
    return(validate_numeric_limits(limits))
  }
  finite_x <- x[is.finite(x)]
  if (length(finite_x) == 0) {
    return(NULL)
  }
  range(finite_x)
}


# Map numeric values using the already resolved palette and limits.
numeric_to_colors <- function(x, palette, limits) {
  if (is.null(limits)) {
    return(rep(NA_character_, length(x)))
  }
  colors <- rep(NA_character_, length(x))
  ok <- is.finite(x)

  if (limits[1] == limits[2]) {
    colors[ok] <- palette[[ceiling(length(palette) / 2)]]
    return(colors)
  }

  breaks <- seq(limits[1], limits[2], length.out = length(palette) + 1)
  colors[ok] <- palette[findInterval(x[ok], breaks, all.inside = TRUE)]
  colors
}

validate_numeric_limits <- function(limits, name = "limits") {
  if (
    !is.numeric(limits) ||
      length(limits) != 2 ||
      anyNA(limits) ||
      !all(is.finite(limits))
  ) {
    stop("'", name, "' must contain two finite numeric values.", call. = FALSE)
  }

  if (limits[1] > limits[2]) {
    stop("'", name, "' must be in increasing order.", call. = FALSE)
  }

  limits
}

# col2rgb also accepts palette indices such as "1" and "009". Those are
# common cluster labels. Validate all distinct candidates in one call.
is_color_column <- function(x) {
  candidates <- unique(x)
  if (!length(candidates) || any(grepl("^[0-9]", candidates))) {
    return(FALSE)
  }
  tryCatch(
    {
      grDevices::col2rgb(candidates)
      TRUE
    },
    error = function(e) FALSE
  )
}
