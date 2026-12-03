# R6 classes, one inheriting from the other

Canvas <- R6Class("Canvas",
  public = list(
    shapes = NULL,
    initialize = function() {
      private$reset()
    },
    add = function(shape) {
      private$check(shape)
      self$shapes <- c(self$shapes, list(shape))
      invisible(self)
    },
    total_area = function() {
      summarise_shapes(self$shapes)$total
    }
  ),
  private = list(
    reset = function() self$shapes <- list(),
    check = function(shape) {
      if (!inherits(shape, "shape")) stop("Not a shape.", call. = FALSE)
    }
  )
)

GridCanvas <- R6Class("GridCanvas",
  inherit = Canvas,
  public = list(
    add = function(shape) {
      super$add(private$snap(shape))
    }
  ),
  private = list(
    snap = function(shape) {
      fields <- lapply(unclass(shape), round)
      new_shape(fields, class(shape)[1])
    }
  )
)
