test_that("match_terms preserves order of occurrence", {
  text <- "love death death love death"
  poem <- match_terms(text, c("love", "death"))
  expect_s3_class(poem, "palimpsest")
  expect_equal(poem$words, c("love", "death", "death", "love", "death"))
  expect_equal(poem$terms, c("love", "death", "death", "love", "death"))
})

test_that("match_terms is case-insensitive by default", {
  text <- "Love LOVE love loVe"
  poem <- match_terms(text, "love")
  expect_length(poem$words, 4L)
  expect_equal(poem$words, c("Love", "LOVE", "love", "loVe"))
})

test_that("case_sensitive = TRUE restricts to exact case", {
  text <- "Love love LOVE"
  poem <- match_terms(text, "love", case_sensitive = TRUE)
  expect_equal(poem$words, "love")
})

test_that("whole_word = TRUE excludes substrings", {
  text <- "love lover beloved lovely"
  poem <- match_terms(text, "love")
  expect_equal(poem$words, "love")
})

test_that("whole_word = FALSE picks up substrings", {
  text <- "lover beloved lovely"
  poem <- match_terms(text, "love", whole_word = FALSE)
  expect_length(poem$words, 3L)
})

test_that("multi-word phrases match at word boundaries", {
  text <- "true love wins; a love is a love; true lover fails."
  poem <- match_terms(text, c("true love", "love"))
  # `true love` should win at position 1 (longer match at same start);
  # remaining loves also matched.
  expect_true("true love" %in% poem$words)
  expect_equal(sum(poem$terms == "true love"), 1L)
  expect_true(sum(poem$terms == "love") >= 2L)
})

test_that("overlaps resolve by earliest start then longest length", {
  text <- "true love"
  poem <- match_terms(text, c("true love", "love"))
  expect_equal(poem$words, "true love")
  expect_equal(poem$terms, "true love")
})

test_that("regex metacharacters in terms are escaped", {
  text <- "a+b matched a+b again but not aXb."
  poem <- match_terms(text, "a+b", whole_word = FALSE)
  expect_length(poem$words, 2L)
  expect_true(all(poem$words == "a+b"))
})

test_that("empty text and bad terms are rejected", {
  expect_error(match_terms("",  "love"), "empty")
  expect_error(match_terms("x", character(0)), "length 1 to 5")
  expect_error(match_terms("x", rep("a", 6)),  "length 1 to 5")
  expect_error(match_terms("x", c("a", "a")),  "unique")
  expect_error(match_terms("x", c("a", NA)),   "NA or empty")
  expect_error(match_terms("x", c("a", "")),   "NA or empty")
})

test_that("colors length must equal terms length", {
  expect_error(
    match_terms("love", "love", colors = c("#000000", "#FFFFFF")),
    "same length"
  )
})

test_that("invalid colours are rejected", {
  expect_error(
    match_terms("love", "love", colors = "not-a-color"),
    "valid R colour"
  )
})

test_that("no matches yields an empty poem", {
  poem <- match_terms("cabbage rutabaga", c("love", "death"))
  expect_length(poem$words, 0L)
  expect_length(poem$terms, 0L)
  expect_equal(poem$meta$n_matches, 0L)
})

test_that("format and as.character work as expected", {
  poem <- match_terms("love death", c("love", "death"))
  expect_equal(format(poem), "love death")
  expect_equal(as.character(poem), c("love", "death"))
})

test_that("print returns the object invisibly", {
  poem <- match_terms("love death", c("love", "death"))
  expect_invisible(print(poem))
})
