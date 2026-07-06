#' Render a palimpsest to a PNG image
#'
#' Uses \pkg{ggplot2} to plot each matched word as coloured text on a
#' rectangular grid. \pkg{ggplot2} is a soft dependency; install it with
#' \code{install.packages("ggplot2")} if it is not already available.
#'
#' @param poem A \code{palimpsest} object.
#' @param file Output file path (\code{.png}). If \code{NULL}, the ggplot
#'   object is returned instead of written to disk.
#' @param words_per_line Integer. Words per line. Default 11.
#' @param font_family Font family. Default \code{"serif"}.
#' @param font_size Text size in ggplot units. Default 4.5.
#' @param bg Background colour. Default \code{"white"}.
#' @param width,height,dpi Passed to \code{\link[ggplot2]{ggsave}}.
#' @return If \code{file} is \code{NULL}, a \code{ggplot} object; otherwise
#'   the file path (invisibly).
#' @examples
#' \dontrun{
#'   poem <- match_terms("love and death, death and love",
#'                       c("love", "death"))
#'   render_png(poem, file = tempfile(fileext = ".png"))
#' }
#' @export
render_png <- function(poem, file = NULL, words_per_line = 11L,
                       font_family = "serif", font_size = 4.5,
                       bg = "white", width = 8, height = 10, dpi = 150) {
  .assert_poem(poem)
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop(
      "render_png() requires the 'ggplot2' package. ",
      "Install it with install.packages(\"ggplot2\").",
      call. = FALSE
    )
  }
  df <- .layout_grid(poem, words_per_line = words_per_line)
  if (nrow(df) == 0L) {
    stop("No matches to render.", call. = FALSE)
  }
  p <- ggplot2::ggplot(df,
                       ggplot2::aes(x = x, y = y,
                                    label = word, color = color)) +
    ggplot2::geom_text(family = font_family, size = font_size,
                       hjust = 0.5, vjust = 0.5) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_y_reverse(expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background   = ggplot2::element_rect(fill = bg, colour = NA),
      panel.background  = ggplot2::element_rect(fill = bg, colour = NA),
      plot.margin       = ggplot2::margin(20, 20, 20, 20)
    )
  if (is.null(file)) return(p)
  ggplot2::ggsave(filename = file, plot = p,
                  width = width, height = height,
                  dpi = dpi, bg = bg)
  invisible(file)
}

.layout_grid <- function(poem, words_per_line) {
  n <- length(poem$words)
  if (n == 0L) {
    return(data.frame(x = numeric(0), y = numeric(0),
                      word = character(0), color = character(0),
                      stringsAsFactors = FALSE))
  }
  wpl <- if (is.na(words_per_line) || is.null(words_per_line) ||
             words_per_line <= 0L) n else as.integer(words_per_line)
  idx <- seq_len(n) - 1L
  data.frame(
    x     = (idx %% wpl) + 1L,
    y     = (idx %/% wpl) + 1L,
    word  = poem$words,
    color = unname(poem$palette[poem$terms]),
    stringsAsFactors = FALSE
  )
}
