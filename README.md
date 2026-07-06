# Palimpsest Poetry

> An R package for making erasure poems from classic text.

The `palimpsest` package extracts every occurrence of up to five terms from any piece
of text and renders them, in order, as a colour-coded poem. It is a
generalisation of Tom Jenks's ([@zimZalla](https://twitter.com/zimZalla))
visual rendering of every "love" and "death" in Shakespeare's *Romeo and
Juliet*.

Non-matching words are dropped. What remains is a ribbon of colour that
traces a theme through a text — a small, useful lens for close reading.

## Install

```r
# from a local clone
install.packages("remotes")
remotes::install_local("path/to/r-poetry-pkg", dependencies = TRUE)

# or from GitHub
remotes::install_github("ajsscott/r-poetry-pkg")
```

Base install brings in `stringi`. To render PNG you also need `ggplot2`; to
render PDF you need `rmarkdown` and a LaTeX installation (`tinytex` is
easiest). To read EPUB files you need `epubr`.

```r
install.packages(c("ggplot2", "rmarkdown", "epubr", "tinytex"))
tinytex::install_tinytex()  # one-time, if you want PDF output
```

## Quickstart

Recreate the Romeo & Juliet piece:

```r
library(palimpsest)

palimpsest(
  text   = "https://www.gutenberg.org/cache/epub/1513/pg1513.txt",
  terms  = c("love", "death"),
  colors = c("#C00000", "#000000"),
  output = c(
    html = "romeo.html",
    png  = "romeo.png",
    pdf  = "romeo.pdf"
  ),
  words_per_line = 11
)
```

That will:

1. Fetch the Project Gutenberg text of *Romeo and Juliet*.
2. Find every whole-word, case-insensitive occurrence of `love` and
   `death` (in order).
3. Emit three files:
   * `romeo.html` — a self-contained HTML page you can open in any browser.
   * `romeo.png` — a ggplot2-rendered image.
   * `romeo.pdf` — a LaTeX-typeset PDF.

## Learn by doing

Any text works. Feed it a raw string:

```r
poem <- palimpsest(
  text  = paste(readLines("frankenstein.txt"), collapse = "\n"),
  terms = c("monster", "friend", "father"),
  # no `colors` -> auto_palette() picks colour-blind-safe defaults
  output = c(html = "frankenstein.html")
)
```

An EPUB (needs `epubr`):

```r
poem <- palimpsest(
  text  = "~/Downloads/dracula.epub",
  terms = c("blood", "night", "cross"),
  output = c(png = "dracula.png")
)
```

Or just inspect the object interactively — matches print with ANSI colour
in supporting terminals:

```r
match_terms(
  text  = "Love is not love which alters when it alteration finds",
  terms = c("love", "true")
)
#> <palimpsest: 2 matches across 2 term(s)>
#>   love                  #C00000  (2)
#>   true                  #000000  (0)
#> Love love
```

## API surface

| Function          | Purpose                                                    |
|-------------------|------------------------------------------------------------|
| `palimpsest()` | One-call end-to-end: read, match, render.                  |
| `read_text()`     | Dispatcher for strings, files, URLs, and EPUB.             |
| `match_terms()`   | Search text; returns a `palimpsest` S3 object.             |
| `render_html()`   | HTML output. Zero extra dependencies.                      |
| `render_png()`    | PNG output via `ggplot2`.                                  |
| `render_pdf()`    | PDF output via `rmarkdown` + LaTeX.                        |
| `auto_palette()`  | Colour-blind-safe default palette (1–5 colours).           |

## Design notes

* **Whole-word matching by default.** `"love"` will match `"Love"` but not
  `"lover"`. Set `whole_word = FALSE` if you want substring behaviour.
* **Multi-word phrases are supported.** `c("true love", "love")` will match
  `"true love"` in preference to `"love"` at the same position.
* **Up to 5 terms.** A hard cap. If you're looking at more than five
  themes at once you probably want a different tool (word cloud, LDA,
  concordance).
* **Ordering.** Matches are emitted in the order they appear in the source,
  never re-sorted by term.

## Attribution

The visual idea belongs to Tom Jenks. This package is a general-purpose
tool that lets you apply the same lens to any text.

## License

MIT.
