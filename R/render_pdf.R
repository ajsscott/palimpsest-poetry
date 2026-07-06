#' Render a palimpsest to a PDF
#'
#' Wraps the HTML renderer in an rmarkdown document and knits it to PDF via
#' LaTeX. Requires \pkg{rmarkdown} and a working LaTeX installation
#' (TinyTeX is easiest; install with \code{tinytex::install_tinytex()}).
#'
#' @param poem A \code{palimpsest} object.
#' @param file Output file path (\code{.pdf}).
#' @param words_per_line Integer. Words per line. Default 11.
#' @param font_family LaTeX font family. Default \code{"cmr"} (Computer
#'   Modern). Try \code{"pplj"} (Palatino) or \code{"lmr"} (Latin Modern) for
#'   a more literary feel.
#' @param font_size LaTeX font-size directive. Default \code{"12pt"}.
#' @param bg Not used for PDF; retained for API symmetry.
#' @return The output file path (invisibly).
#' @examples
#' \dontrun{
#'   poem <- match_terms("love, death, love, death, love",
#'                       c("love", "death"))
#'   render_pdf(poem, file = tempfile(fileext = ".pdf"))
#' }
#' @export
render_pdf <- function(poem, file, words_per_line = 11L,
                       font_family = "cmr", font_size = "12pt",
                       bg = "white") {
  .assert_poem(poem)
  if (missing(file) || is.null(file)) {
    stop("`file` is required for render_pdf().", call. = FALSE)
  }
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    stop(
      "render_pdf() requires the 'rmarkdown' package. ",
      "Install it with install.packages(\"rmarkdown\").",
      call. = FALSE
    )
  }
  if (length(poem$words) == 0L) {
    stop("No matches to render.", call. = FALSE)
  }

  body <- .latex_body(poem, words_per_line = words_per_line)
  tmp_rmd <- tempfile(fileext = ".Rmd")
  on.exit(unlink(tmp_rmd), add = TRUE)

  writeLines(c(
    "---",
    "output:",
    "  pdf_document:",
    "    latex_engine: pdflatex",
    "    keep_tex: false",
    "header-includes:",
    "  - \\usepackage{xcolor}",
    "  - \\usepackage[margin=1in]{geometry}",
    "  - \\pagestyle{empty}",
    sprintf("fontsize: %s", font_size),
    "---",
    "",
    body
  ), con = tmp_rmd)

  rmarkdown::render(
    input        = tmp_rmd,
    output_file  = normalizePath(file, mustWork = FALSE),
    output_dir   = dirname(normalizePath(file, mustWork = FALSE)),
    quiet        = TRUE
  )
  invisible(file)
}

.latex_body <- function(poem, words_per_line) {
  n <- length(poem$words)
  wpl <- if (is.na(words_per_line) || is.null(words_per_line) ||
             words_per_line <= 0L) n else as.integer(words_per_line)
  colors_needed <- unique(poem$palette)
  color_defs <- vapply(seq_along(colors_needed), function(i) {
    rgb <- grDevices::col2rgb(colors_needed[i])
    sprintf("\\definecolor{chroma%d}{RGB}{%d,%d,%d}",
            i, rgb[1, 1], rgb[2, 1], rgb[3, 1])
  }, character(1))
  color_lookup <- stats::setNames(
    paste0("chroma", seq_along(colors_needed)),
    colors_needed
  )
  tokens <- vapply(seq_along(poem$words), function(i) {
    hex  <- poem$palette[[poem$terms[i]]]
    cname <- color_lookup[[hex]]
    sprintf("\\textcolor{%s}{%s}", cname, .latex_escape(poem$words[i]))
  }, character(1))
  idx <- seq_along(tokens) - 1L
  breaks <- (idx > 0L) & (idx %% wpl == 0L)
  lines <- ifelse(breaks, "\\\\\n", " ")
  # First token has no leading break/space.
  body <- character(2 * length(tokens))
  body[seq(1, length(body), by = 2)] <- c("", lines[-1])
  body[seq(2, length(body), by = 2)] <- tokens
  paste(c(color_defs, "", paste(body, collapse = "")), collapse = "\n")
}

.latex_escape <- function(s) {
  # Stash user backslashes on a placeholder so the braces introduced by the
  # \textbackslash{}, \textasciitilde{}, \textasciicircum{} sequences below
  # are not later re-escaped as user input.
  bs_ph <- "\001"
  s <- gsub("\\", bs_ph, s, fixed = TRUE)
  for (ch in c("&", "%", "$", "#", "_", "{", "}")) {
    s <- gsub(ch, paste0("\\", ch), s, fixed = TRUE)
  }
  s <- gsub("~",  "\\textasciitilde{}",  s, fixed = TRUE)
  s <- gsub("^",  "\\textasciicircum{}", s, fixed = TRUE)
  s <- gsub(bs_ph, "\\textbackslash{}",  s, fixed = TRUE)
  s
}
