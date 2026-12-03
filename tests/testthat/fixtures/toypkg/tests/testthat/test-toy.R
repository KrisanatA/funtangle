test_that("top works", {
  expect_equal(length(top(1:3)), 2)
  counter <- Counter$new()
  expect_equal(toypkg:::helper(2), 4)
})
