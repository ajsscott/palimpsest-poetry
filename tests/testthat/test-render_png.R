test_that("render_png returns a ggplot when no file is given (needs ggplot2)", {
  skip_if_not_installed("ggplot2")
  poem <- match_terms("love death love", c("love", "death"))
  p <- render_png(poem)
  expect_s3_class(p, "gg")
})

test_that("render_png writes to disk (needs ggplot2)", {
  skip_if_not_installed("ggplot2")
  poem <- match_terms("love death love", c("love", "death"))
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp))
  render_png(poem, file = tmp, width = 4, height = 2, dpi = 72)
  expect_true(file.exists(tmp))
  expect_gt(file.info(tmp)$size, 0L)
})

test_that("render_png refuses to render an empty poem", {
  skip_if_not_installed("ggplot2")
  poem <- match_terms("nothing matches", "love")
  expect_error(render_png(poem), "No matches")
})
