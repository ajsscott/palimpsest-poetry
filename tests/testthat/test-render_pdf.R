# PDF rendering needs rmarkdown + a working LaTeX toolchain. These tests
# focus on the pure-R pieces (LaTeX body construction, escaping) so that
# they can run in a CI environment without TeX.

test_that(".latex_escape escapes LaTeX metacharacters", {
  esc <- palimpsest:::.latex_escape
  expect_equal(esc("A & B"), "A \\& B")
  expect_equal(esc("50%"),   "50\\%")
  expect_equal(esc("$100"),  "\\$100")
  expect_equal(esc("a_b"),   "a\\_b")
  expect_equal(esc("{x}"),   "\\{x\\}")
  expect_equal(esc("~ok"),   "\\textasciitilde{}ok")
  expect_equal(esc("2^n"),   "2\\textasciicircum{}n")
})

test_that(".latex_escape handles backslashes without doubling", {
  esc <- palimpsest:::.latex_escape
  # A literal backslash must become \textbackslash{}, and any braces
  # inside that replacement must NOT themselves be re-escaped.
  expect_equal(esc("a\\b"), "a\\textbackslash{}b")
})

test_that(".latex_body defines one colour per unique palette entry", {
  poem <- match_terms("love death love", c("love", "death"),
                      colors = c("#C00000", "#000000"))
  body <- palimpsest:::.latex_body(poem, words_per_line = 2L)
  expect_match(body, "\\\\definecolor\\{chroma1\\}\\{RGB\\}", perl = TRUE)
  expect_match(body, "\\\\definecolor\\{chroma2\\}\\{RGB\\}", perl = TRUE)
  # 3 matches, wpl=2, so exactly 1 line break between matches 2 and 3.
  n_breaks <- length(gregexpr("\\\\\\\\", body, perl = TRUE)[[1]])
  expect_equal(n_breaks, 1L)
})

test_that("render_pdf errors on empty poems and non-palimpsest input", {
  skip_if_not_installed("rmarkdown")
  empty <- match_terms("nothing matches", "love")
  expect_error(render_pdf(empty, file = tempfile(fileext = ".pdf")),
               "No matches")
  expect_error(render_pdf("bare string", file = tempfile()),
               "palimpsest object")
})
