# Function factories: each of these makes a new function

scaler <- function(k) {
  force(k)
  function(shape) {
    fields <- lapply(unclass(shape), function(v) v * k)
    new_shape(fields, class(shape)[1])
  }
}

double_size <- scaler(2)
half_size <- scaler(0.5)

circle_areas <- Vectorize(function(r) area(circle(r)))
