#!/usr/bin/env bash
# Local verification. Run from the package root.
#
#   ./verify.sh          # full: check + tests + demo render
#   ./verify.sh quick    # tests only
set -euo pipefail

if ! command -v Rscript >/dev/null; then
  echo "Rscript not found. Install R first: brew install --cask r"
  exit 1
fi

MODE="${1:-full}"

Rscript -e '
  cat("R version:", R.version.string, "\n")
  needed <- c("stringi", "testthat", "devtools", "roxygen2")
  missing <- setdiff(needed, rownames(installed.packages()))
  if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
  soft <- c("ggplot2", "rmarkdown", "knitr", "epubr")
  soft_missing <- setdiff(soft, rownames(installed.packages()))
  if (length(soft_missing))
    install.packages(soft_missing, repos = "https://cloud.r-project.org")
'

echo "=== Regenerate NAMESPACE and man/*.Rd from roxygen comments ==="
Rscript -e 'devtools::document(".")'

if [ "$MODE" = "quick" ]; then
  echo "=== Run tests ==="
  Rscript -e 'devtools::test(".")'
  exit 0
fi

echo "=== R CMD check ==="
Rscript -e 'devtools::check(".", cran = FALSE, error_on = "warning")'

echo "=== Smoke test: recreate the Romeo & Juliet piece from a raw string ==="
Rscript -e '
  devtools::load_all(".")
  text <- readLines("inst/extdata/rj_sample.txt", warn = FALSE)
  poem <- palimpsest(
    text,
    terms  = c("love", "death"),
    colors = c("#C00000", "#000000"),
    output = c(html = "romeo_sample.html"),
    words_per_line = 11
  )
  print(poem)
  cat("Wrote romeo_sample.html\n")
'
