test_that("read_text passes through a single string", {
  expect_equal(read_text("hello world"), "hello world")
})

test_that("read_text collapses multi-element character vectors", {
  expect_equal(read_text(c("a", "b", "c")), "a\nb\nc")
})

test_that("read_text reads from a local file", {
  tmp <- tempfile(fileext = ".txt")
  writeLines(c("first line", "second line"), tmp)
  on.exit(unlink(tmp))
  expect_equal(read_text(tmp), "first line\nsecond line")
})

test_that("read_text auto-detects URLs but does not fetch when source=string", {
  # source=string forces literal interpretation
  expect_equal(read_text("https://example.com", source = "string"),
               "https://example.com")
})

test_that("read_text errors on empty/NA input", {
  expect_error(read_text(character(0)))
  expect_error(read_text(NA_character_))
})

test_that("read_text errors on non-character input", {
  expect_error(read_text(42), "character vector")
})
