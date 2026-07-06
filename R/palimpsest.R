#' Turn text into a chromatic poem
#'
#' High-level convenience wrapper that reads text, extracts term matches, and
#' optionally writes rendered output files.
#'
#' @param text Text input. Either a raw character vector, a file path, a URL,
#'   or an EPUB path. See \code{\link{read_text}} for the auto-detection
#'   rules and how to override them.
#' @param terms Character vector of 1--5 terms or phrases to extract.
#' @param colors Optional character vector of colours (one per term). If
#'   \code{NULL}, \code{\link{auto_palette}} is used.
#' @param output Optional named character vector mapping format names to
#'   output paths, e.g. \code{c(html = "poem.html", png = "poem.png",
#'   pdf = "poem.pdf")}. Any subset is allowed. Set to \code{NULL} to skip
#'   file output.
#' @param words_per_line Integer. Layout width, in matched words, for every
#'   renderer. Default 11.
#' @param font_family Font family passed to the HTML/PNG renderers.
#'   Default \code{"serif"}.
#' @param bg Background colour for the HTML/PNG renderers. Default
#'   \code{"white"}.
#' @param source Input source override. See \code{\link{read_text}}.
#' @param case_sensitive Logical. Default \code{FALSE}.
#' @param whole_word Logical. Default \code{TRUE}.
#' @param ... Additional arguments passed through to the individual renderers
#'   (\code{\link{render_html}}, \code{\link{render_png}},
#'   \code{\link{render_pdf}}).
#' @return A \code{palimpsest} object (invisibly if any files were written).
#' @examples
#' text <- "Love, love, death. Love. Death, love, death, death."
#' poem <- palimpsest(text, terms = c("love", "death"))
#' poem
#' \dontrun{
#'   palimpsest(
#'     text = "https://www.gutenberg.org/cache/epub/1513/pg1513.txt",
#'     terms  = c("love", "death"),
#'     colors = c("#C00000", "#000000"),
#'     output = c(html = "romeo.html", png = "romeo.png")
#'   )
#' }
#' @export
palimpsest <- function(text, terms, colors = NULL, output = NULL,
                          words_per_line = 11L, font_family = "serif",
                          bg = "white",
                          source = c("auto", "string", "file", "url", "epub"),
                          case_sensitive = FALSE, whole_word = TRUE, ...) {
  source <- match.arg(source)
  raw <- read_text(text, source = source)
  poem <- match_terms(
    text           = raw,
    terms          = terms,
    colors         = colors,
    case_sensitive = case_sensitive,
    whole_word     = whole_word
  )
  if (!is.null(output)) {
    if (is.null(names(output)) || any(!nzchar(names(output)))) {
      stop("`output` must be a named vector, e.g. c(html = \"file.html\").",
           call. = FALSE)
    }
    valid <- c("html", "png", "pdf")
    bad <- setdiff(names(output), valid)
    if (length(bad) > 0L) {
      stop(sprintf("Unknown output format(s): %s. Use one of: %s.",
                   paste(bad, collapse = ", "),
                   paste(valid, collapse = ", ")),
           call. = FALSE)
    }
    dots <- list(...)
    if ("html" %in% names(output)) {
      html_args <- c(list(poem = poem, file = output[["html"]],
                          words_per_line = words_per_line,
                          font_family = font_family, bg = bg),
                     dots[intersect(names(dots),
                                    c("font_size", "title", "fragment"))])
      do.call(render_html, html_args)
    }
    if ("png" %in% names(output)) {
      png_args <- c(list(poem = poem, file = output[["png"]],
                         words_per_line = words_per_line,
                         font_family = font_family, bg = bg),
                    dots[intersect(names(dots),
                                   c("font_size", "width", "height", "dpi"))])
      do.call(render_png, png_args)
    }
    if ("pdf" %in% names(output)) {
      pdf_args <- c(list(poem = poem, file = output[["pdf"]],
                         words_per_line = words_per_line,
                         font_family = font_family, bg = bg),
                    dots[intersect(names(dots), c("font_size"))])
      do.call(render_pdf, pdf_args)
    }
    return(invisible(poem))
  }
  poem
}
