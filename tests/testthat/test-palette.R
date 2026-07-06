test_that("auto_palette returns n colours", {
  expect_length(auto_palette(1), 1L)
  expect_length(auto_palette(3), 3L)
  expect_length(auto_palette(5), 5L)
})

test_that("auto_palette rejects invalid n", {
  expect_error(auto_palette(0),  "between 1 and 5")
  expect_error(auto_palette(6),  "between 1 and 5")
  expect_error(auto_palette(NA), "between 1 and 5")
  expect_error(auto_palette("x"), "between 1 and 5")
})

test_that("first two auto colours mimic Romeo & Juliet", {
  p <- auto_palette(2)
  expect_equal(p[1], "#C00000")
  expect_equal(p[2], "#000000")
})
