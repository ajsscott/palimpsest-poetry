#' Extract ordered term matches from text
#'
#' Scans \code{text} for every occurrence of each term in \code{terms} and
#' returns a \code{palimpsest} object holding the matches in the order they
#' appeared in the source.
#'
#' Matching is case-insensitive and word-bounded by default. Overlapping
#' matches are resolved greedily by (earliest start, longest length), so that
#' a specific phrase such as \code{"true love"} takes precedence over the
#' shorter \code{"love"} at the same position.
#'
#' @param text Character. Text to search (a single string; use
#'   \code{\link{read_text}} to obtain one from a file/URL/EPUB).
#' @param terms Character vector of 1--5 terms or phrases to extract.
#' @param colors Optional character vector of colours, one per term, same
#'   length as \code{terms}. If \code{NULL}, \code{\link{auto_palette}} is
#'   used.
#' @param case_sensitive Logical. Default \code{FALSE}.
#' @param whole_word Logical. When \code{TRUE} (default) each term must match
#'   at word boundaries so that \code{"love"} does not match \code{"lover"}.
#' @return An object of class \code{palimpsest} --- a list with elements
#'   \code{words} (matched surface forms in order), \code{terms} (the
#'   canonical term each match belongs to), \code{palette} (named
#'   term-to-colour map), and \code{meta}.
#' @examples
#' text <- "Love is not love which alters when it alteration finds; death, death, death."
#' match_terms(text, c("love", "death"))
#' @export
match_terms <- function(text, terms, colors = NULL,
                        case_sensitive = FALSE, whole_word = TRUE) {
  if (!is.character(text)) {
    stop("`text` must be a character vector.", call. = FALSE)
  }
  text <- paste(text, collapse = "\n")
  if (!nzchar(text)) {
    stop("`text` is empty.", call. = FALSE)
  }
  if (!is.character(terms) || length(terms) < 1L || length(terms) > 5L) {
    stop("`terms` must be a character vector of length 1 to 5.",
         call. = FALSE)
  }
  if (any(is.na(terms)) || any(!nzchar(terms))) {
    stop("`terms` must not contain NA or empty strings.", call. = FALSE)
  }
  if (anyDuplicated(terms)) {
    stop("`terms` must be unique.", call. = FALSE)
  }

  if (is.null(colors)) {
    colors <- auto_palette(length(terms))
  } else {
    if (!is.character(colors) || length(colors) != length(terms)) {
      stop("`colors` must be a character vector the same length as `terms`.",
           call. = FALSE)
    }
    .validate_colors(colors)
  }
  palette <- stats::setNames(colors, terms)

  matches <- .find_all_matches(text, terms,
                               case_sensitive = case_sensitive,
                               whole_word = whole_word)
  matches <- .resolve_overlaps(matches)

  words <- character(length(matches$start))
  if (length(words) > 0L) {
    words <- stringi::stri_sub(text,
                               from = matches$start,
                               to   = matches$end)
  }

  new_palimpsest(
    words   = words,
    terms   = matches$term,
    palette = palette,
    meta = list(
      text_len       = nchar(text),
      n_matches      = length(words),
      case_sensitive = case_sensitive,
      whole_word     = whole_word
    )
  )
}

.find_all_matches <- function(text, terms, case_sensitive, whole_word) {
  starts <- integer(0)
  ends   <- integer(0)
  who    <- character(0)
  for (term in terms) {
    pat <- stringi::stri_replace_all_regex(
      term, "([\\\\^$.|?*+()\\[\\]{}])", "\\\\$1"
    )
    if (whole_word) pat <- paste0("\\b", pat, "\\b")
    if (!case_sensitive) pat <- paste0("(?i)", pat)
    loc <- stringi::stri_locate_all_regex(text, pat)[[1]]
    if (nrow(loc) == 0L || is.na(loc[1, 1])) next
    starts <- c(starts, loc[, 1])
    ends   <- c(ends,   loc[, 2])
    who    <- c(who,    rep(term, nrow(loc)))
  }
  list(start = starts, end = ends, term = who)
}

.resolve_overlaps <- function(m) {
  n <- length(m$start)
  if (n == 0L) return(list(start = integer(0), end = integer(0),
                           term = character(0)))
  lens <- m$end - m$start + 1L
  ord <- order(m$start, -lens)
  s <- m$start[ord]; e <- m$end[ord]; t <- m$term[ord]
  keep <- logical(n)
  last_end <- 0L
  for (i in seq_len(n)) {
    if (s[i] > last_end) {
      keep[i] <- TRUE
      last_end <- e[i]
    }
  }
  list(start = s[keep], end = e[keep], term = t[keep])
}

.validate_colors <- function(colors) {
  ok <- tryCatch({ grDevices::col2rgb(colors); TRUE },
                 error = function(e) FALSE)
  if (!ok) {
    stop("`colors` must be valid R colour specifications (names or hex).",
         call. = FALSE)
  }
  invisible(TRUE)
}

new_palimpsest <- function(words, terms, palette, meta = list()) {
  structure(
    list(words = words, terms = terms, palette = palette, meta = meta),
    class = "palimpsest"
  )
}

#' @export
format.palimpsest <- function(x, ...) {
  if (length(x$words) == 0L) return("<empty palimpsest>")
  paste(x$words, collapse = " ")
}

#' @export
as.character.palimpsest <- function(x, ...) {
  x$words
}

#' @export
print.palimpsest <- function(x, ...) {
  cat(sprintf("<palimpsest: %d matches across %d term(s)>\n",
              length(x$words), length(x$palette)))
  for (i in seq_along(x$palette)) {
    term <- names(x$palette)[i]
    col <- x$palette[[i]]
    n <- sum(x$terms == term)
    cat(sprintf("  %-20s  %s  (%d)\n", term, col, n))
  }
  if (length(x$words) == 0L) return(invisible(x))
  ansi <- .ansi_available()
  words_out <- if (ansi) {
    vapply(seq_along(x$words), function(i) {
      .ansi_color(x$words[i], x$palette[[x$terms[i]]])
    }, character(1))
  } else {
    x$words
  }
  preview <- utils::head(words_out, 40L)
  cat(paste(preview, collapse = " "))
  if (length(x$words) > 40L) cat(" ...")
  cat("\n")
  invisible(x)
}

.ansi_available <- function() {
  if (!isatty(stdout())) return(FALSE)
  term <- Sys.getenv("TERM", "")
  colorterm <- Sys.getenv("COLORTERM", "")
  nzchar(colorterm) || grepl("color|xterm|256", term, ignore.case = TRUE)
}

.ansi_color <- function(text, hex) {
  rgb <- grDevices::col2rgb(hex)
  sprintf("\033[38;2;%d;%d;%dm%s\033[0m",
          rgb[1, 1], rgb[2, 1], rgb[3, 1], text)
}
