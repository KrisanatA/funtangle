test_that("areas are right", {
  expect_equal(area(circle(1)), pi)
  expect_equal(area(square(2)), 4)
})

test_that("bad dimensions are refused", {
  expect_error(circle(-1), "positive")
})

test_that("a canvas adds up its shapes", {
  cv <- Canvas$new()
  cv$add(square(2))$add(rectangle(1, 3))
  expect_equal(cv$total_area(), 7)
})
