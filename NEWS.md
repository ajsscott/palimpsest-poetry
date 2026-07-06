# palimpsest 0.1.0

Initial release.

* `palimpsest()` end-to-end wrapper.
* `read_text()` dispatcher for strings, files, URLs, EPUB.
* `match_terms()` matching engine with case-insensitive whole-word matching
  by default, greedy overlap resolution, and support for multi-word
  phrases.
* Renderers: `render_html()` (base), `render_png()` (requires ggplot2),
  `render_pdf()` (requires rmarkdown + LaTeX).
* `auto_palette()` — colour-blind-safe default palette, up to 5 colours.
