# Constructors -------------------------------------------------------------

new_shape <- function(fields, class) {
  validate_dims(unlist(fields))
  structure(fields, class = c(class, "shape"))
}

validate_dims <- function(x) {
  if (!is.numeric(x) || any(x <= 0)) {
    stop("Dimensions must be positive numbers.", call. = FALSE)
  }
  invisible(x)
}

circle <- function(r) new_shape(list(r = r), "circle")

rectangle <- function(w, h) new_shape(list(w = w, h = h), "rectangle")

square <- function(side) rectangle(side, side)

# S3 generics and methods --------------------------------------------------

area <- function(shape, ...) UseMethod("area")
area.circle <- function(shape, ...) pi * shape$r^2
area.rectangle <- function(shape, ...) shape$w * shape$h
area.default <- function(shape, ...) {
  stop("Don't know the area of a ", class(shape)[1], call. = FALSE)
}

perimeter <- function(shape, ...) UseMethod("perimeter")
perimeter.circle <- function(shape, ...) 2 * pi * shape$r
perimeter.rectangle <- function(shape, ...) 2 * (shape$w + shape$h)

format.shape <- function(x, ...) {
  sprintf("<%s: area %.2f>", toTitleCase(class(x)[1]), area(x))
}

print.shape <- function(x, ...) {
  cat(format(x), "\n")
  invisible(x)
}

# Using them ---------------------------------------------------------------

describe_shape <- function(shape) {
  kind <- classify(shape)
  paste0(format(shape), ", perimeter ", round(perimeter(shape), 2), " (", kind, ")")
}

classify <- function(shape) {
  a <- area(shape)
  if (inherits(shape, "circle")) {
    if (a > 100) "large circle" else "circle"
  } else if (inherits(shape, "rectangle")) {
    if (shape$w == shape$h && a > 100) {
      "large square"
    } else if (shape$w == shape$h) {
      "square"
    } else {
      switch(as.character(sign(shape$w - shape$h)),
        "1" = "wide rectangle",
        "-1" = "tall rectangle",
        "rectangle"
      )
    }
  } else {
    "unknown"
  }
}

summarise_shapes <- function(shapes) {
  areas <- vapply(shapes, area, numeric(1))
  list(n = length(shapes), median_area = median(areas), total = sum(areas))
}

# Dead code: nothing calls these any more
area_from_radius <- function(r) 3.14159 * r * r
old_describe <- function(shape) paste("A shape of area", area_from_radius(shape$r))
