is_finite_scalar <- function(x) {
  is.numeric(x) && is.null(dim(x)) && length(x) == 1L && is.finite(x)
}

is_count <- function(x, minimum = 1) {
  is_finite_scalar(x) &&
    x >= minimum &&
    x <= .Machine$integer.max &&
    x == trunc(x)
}

validate_logical_scalar <- function(x, name) {
  if (!is.logical(x) || !is.null(dim(x)) || length(x) != 1L || is.na(x)) {
    stop(name, " must be a single non-missing logical value.", call. = FALSE)
  }
}
