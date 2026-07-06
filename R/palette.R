#' Automatic colour palette
#'
#' Returns a colour-blind-friendly palette of length \code{n}. The first two
#' colours mimic Tom Jenks's \emph{Romeo and Juliet} rendering (bold red and
#' black). Additional colours are chosen from a deuteranopia-safe set adapted
#' from Okabe & Ito (2008).
#'
#' @param n Integer between 1 and 5.
#' @return Character vector of hex colours of length \code{n}.
#' @examples
#' auto_palette(2)
#' auto_palette(5)
#' @export
auto_palette <- function(n) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1L || n > 5L) {
    stop("`n` must be an integer between 1 and 5.", call. = FALSE)
  }
  n <- as.integer(n)
  base <- c(
    "#C00000",  # bold red
    "#000000",  # black
    "#005A9C",  # deep blue
    "#006A2C",  # deep green
    "#B36B00"   # deep orange
  )
  base[seq_len(n)]
}
