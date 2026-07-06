#' Render a palimpsest to HTML
#'
#' Produces a self-contained HTML document (or fragment) with each matched
#' word wrapped in a coloured \code{<span>}. Non-matching words are dropped.
#'
#' @param poem A \code{palimpsest} object from \code{\link{match_terms}} or
#'   \code{\link{palimpsest}}.
#' @param file Optional output path. If \code{NULL} the HTML is returned as a
#'   character string.
#' @param words_per_line Integer. Line-wrap width in matched words. Default 11
#'   (matches Tom Jenks's rendering). Set to \code{NA} to emit no explicit
#'   line breaks and let the browser wrap.
#' @param font_family CSS font family. Default \code{"serif"}.
#' @param font_size CSS font size. Default \code{"18px"}.
#' @param bg CSS background colour. Default \code{"white"}.
#' @param title HTML \code{<title>}. Default \code{"palimpsest"}.
#' @param fragment Logical. When \code{TRUE}, emits only the styled
#'   \code{<div>}, suitable for embedding. Default \code{FALSE}.
#' @return Character string containing the HTML (invisibly when \code{file}
#'   is written).
#' @examples
#' poem <- match_terms("love and death and love", c("love", "death"))
#' cat(render_html(poem, words_per_line = 5))
#' @export
render_html <- function(poem, file = NULL, words_per_line = 11L,
                        font_family = "serif", font_size = "18px",
                        bg = "white", title = "palimpsest",
                        fragment = FALSE) {
  .assert_poem(poem)
  spans <- .html_spans(poem, words_per_line = words_per_line)
  body <- sprintf(
    '<div class="palimpsest" style="font-family:%s;font-size:%s;background:%s;padding:24px;line-height:1.6;">\n%s\n</div>',
    .css_escape(font_family), .css_escape(font_size), .css_escape(bg),
    spans
  )
  html <- if (fragment) body else .html_document(body, title = title, bg = bg)
  if (!is.null(file)) {
    writeLines(html, con = file, useBytes = TRUE)
    return(invisible(html))
  }
  html
}

.html_spans <- function(poem, words_per_line) {
  if (length(poem$words) == 0L) return("<em>no matches</em>")
  parts <- vapply(seq_along(poem$words), function(i) {
    sprintf('<span style="color:%s">%s</span>',
            poem$palette[[poem$terms[i]]],
            .html_escape(poem$words[i]))
  }, character(1))
  if (is.na(words_per_line) || is.null(words_per_line) ||
      words_per_line <= 0L) {
    return(paste(parts, collapse = " "))
  }
  wpl <- as.integer(words_per_line)
  chunks <- split(parts,
                  ceiling(seq_along(parts) / wpl))
  lines <- vapply(chunks, paste, character(1), collapse = " ")
  paste(lines, collapse = "<br>\n")
}

.html_document <- function(body, title, bg) {
  paste0(
    '<!doctype html>\n',
    '<html lang="en"><head>\n',
    '<meta charset="utf-8">\n',
    sprintf('<title>%s</title>\n', .html_escape(title)),
    sprintf('<style>body{margin:0;background:%s;}</style>\n',
            .css_escape(bg)),
    '</head>\n<body>\n',
    body,
    '\n</body></html>\n'
  )
}

.html_escape <- function(s) {
  s <- gsub("&", "&amp;",  s, fixed = TRUE)
  s <- gsub("<", "&lt;",   s, fixed = TRUE)
  s <- gsub(">", "&gt;",   s, fixed = TRUE)
  s <- gsub('"', "&quot;", s, fixed = TRUE)
  s
}

.css_escape <- function(s) {
  gsub("[<>\"'()]", "", s)
}

.assert_poem <- function(poem) {
  if (!inherits(poem, "palimpsest")) {
    stop("`poem` must be a palimpsest object (see `match_terms()`).",
         call. = FALSE)
  }
  invisible(TRUE)
}
