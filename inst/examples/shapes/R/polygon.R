# An S4 class with a generic, methods and a validity check

setClass("Polygon", representation(sides = "numeric", length = "numeric"))

setValidity("Polygon", function(object) {
  if (object@sides < 3) "A polygon needs at least 3 sides" else TRUE
})

setGeneric("corners", function(shape) standardGeneric("corners"))

setMethod("corners", "Polygon", function(shape) shape@sides)

setMethod("show", "Polygon", function(object) {
  cat("<Polygon:", corners(object), "sides of length", object@length, ">\n")
})

polygon <- function(sides, length = 1) {
  methods::new("Polygon", sides = sides, length = length)
}
