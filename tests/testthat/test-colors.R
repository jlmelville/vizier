test_that("public base rendering preserves categorical selection and ordering", {
  coords <- cbind(1:3, 4:6)
  palette <- c("red", "blue")
  for (labels in list(c("a", "b", "a"), data.frame(label = c("a", "b", "a")))) {
    expect_identical(
      base_colors(coords, labels, color_scheme = palette),
      grDevices::adjustcolor(c("red", "blue", "red"))
    )
  }
  meta <- data.frame(
    label = factor(c("a", "b", "a")),
    color1 = c("red", "blue", "red"),
    color2 = c("#111111", "#222222", "#333333"),
    value = c(3, 1, 2)
  )
  expect_identical(
    base_colors(coords, meta),
    grDevices::adjustcolor(meta$color2)
  )
  labels <- factor(c("b", "a", "b"), levels = c("b", "a"))
  expect_identical(
    base_colors(coords, labels, color_scheme = palette),
    grDevices::adjustcolor(c("red", "blue", "red"))
  )
  meta <- data.frame(id = paste0("row", 1:3), value = c(3, 1, 2))
  expect_warning(actual <- base_colors(coords, meta), "column directly")
  expect_identical(actual, base_colors(coords))
})

test_that("custom palettes return the requested length", {
  expect_identical(
    vizier:::make_palette(2, c("red", "green", "blue")),
    c("red", "green")
  )
})

test_that("only implicit categorical and row colors move pale grey last", {
  original <- unname(grDevices::palette.colors(palette = "Polychrome 36"))
  reordered <- original[c(1, 3:36, 2)]
  for (n in c(2, 3, 36)) {
    i <- seq_len(n)
    xy <- cbind(i, i)
    group <- factor(i)
    expect_identical(
      base_colors(xy, group),
      grDevices::adjustcolor(reordered[i])
    )
    expect_identical(base_colors(xy), grDevices::adjustcolor(reordered[i]))
    expect_identical(
      base_colors(xy, group, color_scheme = "Polychrome 36"),
      grDevices::adjustcolor(original[i])
    )
  }
})

test_that("default categorical palette falls back for more than 36 colors", {
  expect_length(suppressWarnings(vizier:::make_palette(37)), 37)
})

test_that("paletteer shorthand supports continuous and discrete types", {
  expect_length(vizier:::make_palette(3, "RColorBrewer::Dark2::c"), 3)
  expect_length(vizier:::make_palette(3, "RColorBrewer::Dark2::continuous"), 3)
  expect_length(vizier:::make_palette(3, "RColorBrewer::Dark2::d"), 3)
  expect_length(vizier:::make_palette(3, "RColorBrewer::Dark2::discrete"), 3)
})

test_that("public numeric colors handle non-finite and constant values", {
  coords <- cbind(1:5, 6:10)
  colors <- base_colors(
    coords,
    c(1, NA, Inf, -Inf, 2),
    color_scheme = c("red", "blue"),
    num_colors = 2
  )
  expect_identical(colors, grDevices::adjustcolor(c("red", NA, NA, NA, "blue")))
  colors <- base_colors(
    coords[1:3, ],
    c(5, 5, NA),
    color_scheme = c("red", "blue", "green"),
    num_colors = 3
  )
  expect_identical(colors, grDevices::adjustcolor(c("blue", "blue", NA)))
  colors <- base_colors(coords[1:3, ], c(NA_real_, Inf, -Inf))
  expect_identical(colors, grDevices::adjustcolor(rep(NA_character_, 3)))
  expect_error(
    base_colors(coords, 1:5, limits = c(1, NA)),
    "finite numeric values"
  )
  expect_error(
    base_colors(coords, 1:5, limits = c(2, 1)),
    "in increasing order"
  )
  expect_error(base_colors(coords, 1:5, num_colors = 0), "positive integer")
})

# These resolver tests protect the shared specification's row selection and
# palette metadata, which renderer output alone cannot fully distinguish.
test_that("color resolution reverses palettes without changing identity colors", {
  labels <- factor(c("a", "a", "b"), levels = c("a", "b"))
  forward <- vizier:::resolve_colors(
    labels,
    NULL,
    n = 3,
    color_scheme = c("red", "blue")
  )
  reversed <- vizier:::resolve_colors(
    labels,
    NULL,
    n = 3,
    color_scheme = c("red", "blue"),
    rev = TRUE
  )
  identity <- vizier:::resolve_colors(
    c("red", "red", "blue"),
    NULL,
    n = 3,
    rev = TRUE
  )

  expect_identical(forward$colors, c("red", "red", "blue"))
  expect_identical(reversed$colors, c("blue", "blue", "red"))
  expect_identical(identity$colors, c("red", "red", "blue"))
})

test_that("numeric resolution uses and reverses the Viridis default", {
  forward <- vizier:::resolve_colors(c(1, 2, 3), NULL, n = 3, num_colors = 3)
  reversed <- vizier:::resolve_colors(
    c(1, 2, 3),
    NULL,
    n = 3,
    num_colors = 3,
    rev = TRUE
  )

  expect_identical(
    forward$palette,
    grDevices::hcl.colors(3, palette = "Viridis")
  )
  expect_identical(reversed$palette, rev(forward$palette))
  expect_false(identical(forward$palette, vizier:::make_palette(3)))
})

test_that("row defaults are stable Polychrome prefixes then Dynamic HCL", {
  row36 <- vizier:::resolve_colors(NULL, NULL, n = 36)
  row37 <- vizier:::resolve_colors(NULL, NULL, n = 37)

  expect_identical(
    row36$colors,
    unname(grDevices::palette.colors(36, palette = "Polychrome 36"))[c(
      1,
      3:36,
      2
    )]
  )
  expect_identical(
    row37$colors,
    grDevices::hcl.colors(37, palette = "Dynamic")
  )
})

test_that("direct character vectors are categorical while data-frame inference is conservative", {
  one_level <- vizier:::resolve_colors(rep("group", 2), NULL, n = 2)
  unique_values <- vizier:::resolve_colors(c("a", "b"), NULL, n = 2)
  expect_warning(
    inferred <- vizier:::resolve_colors(
      data.frame(id = c("a", "b")),
      NULL,
      n = 2
    ),
    "column directly"
  )

  expect_identical(one_level$kind, "discrete")
  expect_identical(unique_values$kind, "discrete")
  expect_identical(inferred$kind, "row")
})

test_that("named categorical palettes map by category name", {
  palette <- c(a = "red", b = "blue", unused = "green")
  labels <- factor(c("b", "a", "b"), levels = c("b", "a"))
  resolved <- vizier:::resolve_colors(
    labels,
    NULL,
    n = 3,
    color_scheme = palette
  )
  reversed <- vizier:::resolve_colors(
    labels,
    NULL,
    n = 3,
    color_scheme = palette,
    rev = TRUE
  )

  expect_identical(resolved$colors, c("blue", "red", "blue"))
  expect_identical(reversed$colors, c("red", "blue", "red"))
  expect_error(
    vizier:::resolve_colors(labels, NULL, n = 3, color_scheme = c(a = "red")),
    "missing observed categories"
  )
  expect_error(
    vizier:::resolve_colors(
      labels,
      NULL,
      n = 3,
      color_scheme = c(a = "red", "blue")
    ),
    "complete, unique, and non-empty"
  )
})

test_that("numeric top selection is exact, stable, and distinct from missing values", {
  resolved <- vizier:::resolve_colors(
    c(10, 10, 5, NA),
    NULL,
    n = 4,
    color_scheme = c("black", "white"),
    num_colors = 2,
    top = 1,
    NA_color = "grey"
  )

  expect_identical(resolved$keep, c(TRUE, FALSE, FALSE, FALSE))
  expect_false(is.na(resolved$colors[[1]]))
  expect_true(all(is.na(resolved$colors[-1])))
  expect_error(
    vizier:::resolve_colors(c(1, 2), NULL, n = 2, top = 3),
    "positive integer"
  )
  expect_error(
    vizier:::resolve_colors(c("a", "b"), NULL, n = 2, top = 1),
    "only supported"
  )
})

test_that("resolve_colors returns renderer-neutral specifications", {
  specs <- list(
    identity = vizier:::resolve_colors(NULL, "#AA0000", n = 2),
    discrete = vizier:::resolve_colors(
      factor(c("a", "b")),
      NULL,
      n = 2,
      color_scheme = c("red", "blue")
    ),
    continuous = vizier:::resolve_colors(
      c(3, 1, NA),
      NULL,
      n = 3,
      color_scheme = c("black", "white"),
      top = 1
    ),
    row = vizier:::resolve_colors(NULL, NULL, n = 2)
  )

  expect_identical(
    unname(vapply(specs, `[[`, character(1), "kind")),
    names(specs)
  )
  expect_identical(specs$identity$keep, c(TRUE, TRUE))
  expect_identical(specs$discrete$palette, c(a = "red", b = "blue"))
  expect_identical(specs$continuous$keep, c(TRUE, FALSE, FALSE))
  expect_length(specs$row$colors, 2)
})

test_that("numeric strings and explicitly mapped color names are categories", {
  xy <- cbind(1:4, 4:1)
  expected <- grDevices::adjustcolor(rep(c("orange", "blue"), 2))
  for (keys in list(c("1", "9"), c("001", "009"), c("red", "green"))) {
    scheme <- stats::setNames(c("orange", "blue"), keys)
    for (x in list(rep(keys, 2), factor(rep(keys, 2)))) {
      expect_identical(base_colors(xy, x, color_scheme = scheme), expected)
      expect_error(
        base_colors(xy, x, color_scheme = scheme[1]),
        "missing observed"
      )
    }
  }
  expect_identical(
    base_colors(xy, factor(c(1, 9, 1, 9)), color_scheme = c("orange", "blue")),
    expected
  )
  expect_identical(
    base_colors(xy, colors = "green", color_scheme = c(red = "blue")),
    grDevices::adjustcolor(rep("green", 4))
  )
})

test_that("metadata inference uses the last eligible column by position", {
  xy <- cbind(1:4, 4:1)
  group <- rep(c("a", "b"), 2)
  palette <- c("red", "blue")
  expected <- grDevices::adjustcolor(rep(palette, 2))
  meta <- data.frame(
    group = group,
    id = c("a", "b", "c", NA),
    empty = factor(rep(NA, 4), levels = "unused")
  )
  expect_identical(base_colors(xy, meta, color_scheme = palette), expected)
  meta <- data.frame(
    group = factor(rev(group)),
    group = factor(group),
    id = sprintf("%03d", 1:4),
    check.names = FALSE
  )
  expect_message(
    actual <- base_colors(xy, meta, color_scheme = palette, verbose = TRUE),
    "column 2 .*categories"
  )
  expect_identical(actual, expected)
  meta <- data.frame(
    color = rep("red", 4),
    color = rep("blue", 4),
    check.names = FALSE
  )
  expect_identical(
    base_colors(xy, meta),
    grDevices::adjustcolor(rep("blue", 4))
  )
  expect_message(
    expect_warning(
      base_colors(xy, data.frame(id = letters[1:4]), verbose = TRUE),
      "column directly"
    ),
    "one color per row"
  )
  expect_message(base_colors(xy, meta, verbose = TRUE), "literal colors")
  expect_message(
    base_colors(xy, colors = "red", color_scheme = palette, verbose = TRUE),
    "ignoring 'color_scheme'"
  )
})

test_that("empty labels are missing and empty groups need no palette", {
  xy <- cbind(1:4, 4:1)
  for (x in list(
    rep(NA_character_, 4),
    factor(rep(NA, 4)),
    factor(rep(NA, 4), levels = "unused")
  )) {
    expect_identical(
      base_colors(xy, x, NA_color = "grey50", color_scheme = function(n) {
        stop("unused")
      }),
      grDevices::adjustcolor(rep("grey50", 4))
    )
  }
  literal <- c("green", "", "blue", NA)
  for (x in list(literal, data.frame(shade = factor(literal)))) {
    expect_identical(
      base_colors(xy, x, NA_color = "grey50"),
      grDevices::adjustcolor(c("green", "grey50", "blue", "grey50"))
    )
  }
  labels <- c("", "a", "b", "a")
  for (x in list(labels, factor(labels))) {
    expect_identical(
      base_colors(xy, x, color_scheme = c("red", "blue")),
      grDevices::adjustcolor(c(NA, "red", "blue", "red"))
    )
  }
  expect_identical(
    base_colors(xy, factor(rep("a", 4)), limits = "ignored"),
    base_colors(xy, rep("a", 4))
  )
})

test_that("palette functions and integer controls report invalid sizes directly", {
  xy <- cbind(1:3, 3:1)
  for (n in c(2, 4)) {
    expect_error(
      base_colors(xy, color_scheme = function(k) rep("red", n)),
      paste0("returned ", n, " colors, expected 3")
    )
  }
  expect_length(base_colors(xy, color_scheme = grDevices::rainbow), 3)
  expect_no_warning(expect_error(
    embed_plot(xy, 1:3, num_colors = 2^31),
    "'num_colors'"
  ))
  expect_no_warning(expect_error(embed_plot(xy, 1:3, top = 2^31), "'top'"))
})

test_that("numeric scales span fixed palettes and respect explicit sampling", {
  xy <- cbind(1:3, 4:6)
  viridis <- grDevices::hcl.colors(256, "Viridis")
  r <- grDevices::palette.colors(palette = "Okabe-Ito")
  blues <- "RColorBrewer::Blues"
  b <- as.character(paletteer::paletteer_d(blues))
  mapped <- function(p, n = 4, rev = FALSE) {
    base_colors(xy, 1:3, color_scheme = p, num_colors = n, rev = rev)
  }
  for (case in list(
    list(viridis, viridis, 15),
    list("Okabe-Ito", r, 4),
    list(blues, b, 4)
  )) {
    ends <- grDevices::adjustcolor(unname(case[[2]][c(1, length(case[[2]]))]))
    expect_identical(mapped(case[[1]], case[[3]])[c(1, 3)], ends)
    expect_identical(mapped(case[[1]], case[[3]], TRUE)[c(1, 3)], rev(ends))
    expect_identical(mapped(case[[1]], 1), rep(ends[1], 3))
  }
  a <- c("#00000000", "#00000040", "#00000080", "#000000C0", "#000000FF")
  expect_identical(mapped(a, NULL), a[c(1, 3, 5)])
  for (suffix in c("::d", "::discrete")) {
    expect_identical(mapped(paste0(blues, suffix), 3), b[1:3])
  }
  for (suffix in c("::c", "::continuous")) {
    expect_identical(
      mapped(paste0(blues, suffix), 3),
      as.character(paletteer::paletteer_d(blues, 3, type = "continuous"))
    )
  }
  expect_identical(
    mapped("cartography::blue.pal", 3),
    as.character(paletteer::paletteer_dynamic("cartography::blue.pal", 3))
  )
  expect_identical(
    mapped(
      function(n) {
        expect_equal(n, 3)
        b[seq_len(n)]
      },
      3
    ),
    b[1:3]
  )
})

test_that("logical categories retain their meaning and unsupported input fails", {
  xy <- cbind(1:3, 4:6)
  for (x in list(c(TRUE, FALSE, NA), rep(TRUE, 3), rep(NA, 3))) {
    expect_identical(
      base_colors(xy, x),
      base_colors(xy, factor(x, levels = c(FALSE, TRUE)))
    )
  }
  expect_identical(
    base_colors(
      xy,
      c(TRUE, FALSE, TRUE),
      color_scheme = c("TRUE" = "red", "FALSE" = "blue")
    ),
    grDevices::adjustcolor(c("red", "blue", "red"))
  )
  for (x in list(as.Date("2020-01-01") + 1:3, as.list(1:3))) {
    expect_error(base_colors(xy, x), "'x'")
    expect_no_warning(base_colors(xy, x, colors = "red"))
  }
  for (x in list(
    data.frame(n = 1:3),
    data.frame(flag = c(TRUE, FALSE, TRUE))
  )) {
    expect_warning(actual <- base_colors(xy, x), "column directly")
    expect_identical(actual, base_colors(xy))
  }
  expect_error(base_colors(xy, 1:3, color_scheme = "red"), "colors =")
  expect_error(
    base_colors(xy, c(1, NA, 3), NA_color = c("red", "blue")),
    "NA_color"
  )
})

test_that("plotting controls reject arrays and counts outside integer range", {
  xy <- cbind(1:3, 4:6)
  expect_error(embed_plot(xy, cex = matrix(1)), "cex")
  expect_error(embed_plot(xy, pc_axes = matrix(TRUE)), "pc_axes")
  expect_error(embed_plot(xy, alpha_scale = matrix(1)), "alpha_scale")
  for (bad in list(matrix(1), 2^31)) {
    expect_error(embed_plot(xy, 1:3, top = bad), "top")
    expect_error(embed_plot(xy, 1:3, num_colors = bad), "num_colors")
    expect_error(turbo(bad), "'n'")
  }
  colors <- base_colors(xy, c(3, 1, NA), top = 1, NA_color = "orange")
  expect_equal(grDevices::col2rgb(colors, alpha = TRUE)[4, ], c(255, 0, 0))
})
