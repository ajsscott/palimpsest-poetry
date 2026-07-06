test_that("palimpsest end-to-end from raw string", {
  poem <- palimpsest("love death love death love", c("love", "death"))
  expect_s3_class(poem, "palimpsest")
  expect_length(poem$words, 5L)
})

test_that("palimpsest writes HTML output when requested", {
  tmp <- tempfile(fileext = ".html")
  on.exit(unlink(tmp))
  invisible(palimpsest(
    "love death love", c("love", "death"),
    output = c(html = tmp)
  ))
  expect_true(file.exists(tmp))
})

test_that("palimpsest rejects unknown output formats", {
  expect_error(
    palimpsest("love", "love", output = c(gif = "x.gif")),
    "Unknown output format"
  )
})

test_that("palimpsest rejects unnamed output vector", {
  expect_error(
    palimpsest("love", "love", output = c("x.html")),
    "must be a named vector"
  )
})
