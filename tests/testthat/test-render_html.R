test_that("render_html returns a self-contained document by default", {
  poem <- match_terms("love death love", c("love", "death"))
  html <- render_html(poem)
  expect_match(html, "<!doctype html>", fixed = TRUE)
  expect_match(html, "<title>palimpsest</title>", fixed = TRUE)
  expect_match(html, "color:#C00000", fixed = TRUE)   # love
  expect_match(html, "color:#000000", fixed = TRUE)   # death
})

test_that("render_html fragment omits <html> boilerplate", {
  poem <- match_terms("love death", c("love", "death"))
  html <- render_html(poem, fragment = TRUE)
  expect_false(grepl("<!doctype html>", html, fixed = TRUE))
  expect_match(html, "<div class=\"palimpsest\"", fixed = TRUE)
})

test_that("render_html words_per_line inserts <br> at the right places", {
  poem <- match_terms("love love love love love love", "love")
  html <- render_html(poem, fragment = TRUE, words_per_line = 2L)
  # 6 words in chunks of 2 -> 2 <br> separators
  expect_equal(length(gregexpr("<br>", html, fixed = TRUE)[[1]]), 2L)
})

test_that("render_html escapes HTML metacharacters in matched words", {
  poem <- match_terms("Ampersand & lives here.", "&", whole_word = FALSE)
  html <- render_html(poem, fragment = TRUE)
  expect_match(html, "&amp;", fixed = TRUE)
})

test_that("render_html writes to disk when file is provided", {
  poem <- match_terms("love death", c("love", "death"))
  tmp <- tempfile(fileext = ".html")
  on.exit(unlink(tmp))
  invisible(render_html(poem, file = tmp))
  expect_true(file.exists(tmp))
  content <- paste(readLines(tmp, warn = FALSE), collapse = "\n")
  expect_match(content, "color:#C00000", fixed = TRUE)
})

test_that("render_html rejects non-palimpsest input", {
  expect_error(render_html("just a string"), "palimpsest object")
})
