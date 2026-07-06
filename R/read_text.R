#' Read text from a string, file, URL, or EPUB
#'
#' A small dispatcher that returns a single character string given any of the
#' supported inputs. It auto-detects the input type by inspecting \code{x}:
#'
#' \itemize{
#'   \item character vector of length > 1: collapsed with newlines
#'   \item single string that starts with \code{http://} or \code{https://}: downloaded
#'   \item single string that names an existing file: read from disk
#'     (\code{.epub} handled via the \pkg{epubr} package)
#'   \item any other single string: treated as literal text
#' }
#'
#' Set \code{source} explicitly to bypass auto-detection.
#'
#' @param x Character. Raw text, a file path, or a URL.
#' @param source One of \code{"auto"}, \code{"string"}, \code{"file"},
#'   \code{"url"}, or \code{"epub"}. Defaults to \code{"auto"}.
#' @param encoding File/URL encoding, passed to \code{\link{readLines}} or
#'   \code{\link[utils]{download.file}}. Defaults to \code{"UTF-8"}.
#' @return A single character string with newlines preserved.
#' @examples
#' read_text("Two households, both alike in dignity.")
#' \dontrun{
#'   read_text("https://www.gutenberg.org/cache/epub/1513/pg1513.txt")
#'   read_text("~/Downloads/pg1513.txt")
#'   read_text("~/Downloads/frankenstein.epub")
#' }
#' @export
read_text <- function(x, source = c("auto", "string", "file", "url", "epub"),
                      encoding = "UTF-8") {
  source <- match.arg(source)
  if (!is.character(x)) {
    stop("`x` must be a character vector.", call. = FALSE)
  }
  if (length(x) > 1L) return(paste(x, collapse = "\n"))
  if (length(x) == 0L || is.na(x)) {
    stop("`x` is empty or NA.", call. = FALSE)
  }

  if (source == "auto") {
    source <- .detect_source(x)
  }

  switch(source,
    string = x,
    file   = .read_local_file(x, encoding = encoding),
    url    = .read_url(x, encoding = encoding),
    epub   = .read_epub(x)
  )
}

.detect_source <- function(x) {
  if (grepl("^https?://", x, ignore.case = TRUE)) {
    return("url")
  }
  if (file.exists(x)) {
    if (grepl("\\.epub$", x, ignore.case = TRUE)) return("epub")
    return("file")
  }
  "string"
}

.read_local_file <- function(path, encoding = "UTF-8") {
  path <- path.expand(path)
  if (!file.exists(path)) {
    stop(sprintf("File not found: %s", path), call. = FALSE)
  }
  if (grepl("\\.epub$", path, ignore.case = TRUE)) {
    return(.read_epub(path))
  }
  con <- file(path, encoding = encoding)
  on.exit(close(con), add = TRUE)
  paste(readLines(con, warn = FALSE), collapse = "\n")
}

.read_url <- function(url, encoding = "UTF-8") {
  tmp <- tempfile(fileext = .url_ext(url))
  on.exit(unlink(tmp), add = TRUE)
  status <- tryCatch(
    utils::download.file(url, destfile = tmp, quiet = TRUE, mode = "wb"),
    error = function(e) {
      stop(sprintf("Failed to download %s: %s", url, conditionMessage(e)),
           call. = FALSE)
    }
  )
  if (!identical(status, 0L) && !is.null(status)) {
    stop(sprintf("Non-zero exit downloading %s", url), call. = FALSE)
  }
  if (grepl("\\.epub$", url, ignore.case = TRUE)) {
    return(.read_epub(tmp))
  }
  con <- file(tmp, encoding = encoding)
  on.exit(close(con), add = TRUE, after = FALSE)
  paste(readLines(con, warn = FALSE), collapse = "\n")
}

.read_epub <- function(path) {
  if (!requireNamespace("epubr", quietly = TRUE)) {
    stop(
      "Reading EPUB requires the 'epubr' package. ",
      "Install it with install.packages(\"epubr\").",
      call. = FALSE
    )
  }
  path <- path.expand(path)
  if (!file.exists(path)) {
    stop(sprintf("EPUB file not found: %s", path), call. = FALSE)
  }
  book <- epubr::epub(path)
  if (!"data" %in% names(book) || length(book$data) == 0L) {
    stop("No readable chapters found in EPUB.", call. = FALSE)
  }
  ## epubr returns a tibble with one row per book; $data is a list of chapter
  ## data frames. Concatenate the `text` column across all chapters.
  chapter_texts <- unlist(lapply(book$data, function(d) {
    if (is.data.frame(d) && "text" %in% names(d)) d$text else character()
  }), use.names = FALSE)
  paste(chapter_texts, collapse = "\n\n")
}

.url_ext <- function(url) {
  ext <- tools::file_ext(sub("\\?.*$", "", url))
  if (nzchar(ext)) paste0(".", ext) else ""
}
