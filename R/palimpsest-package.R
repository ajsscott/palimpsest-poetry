#' palimpsest: chromatic poems from classic text
#'
#' Extract every occurrence of up to five terms from any piece of text and
#' render them, in order, as a colour-coded poem. Inspired by Tom Jenks's
#' visual rendering of every "love" and "death" in Shakespeare's
#' \emph{Romeo and Juliet}.
#'
#' The primary entry point is \code{\link{palimpsest}}. See its help page
#' and the package vignette \code{vignette("palimpsest")} for examples.
#'
#' @docType package
#' @name palimpsest-package
#' @keywords internal
"_PACKAGE"

## Silence R CMD check "no visible binding" notes for ggplot2 NSE
## aesthetic mappings in render_png().
if (getRversion() >= "2.15.1") {
  utils::globalVariables(c("x", "y", "word", "color"))
}
