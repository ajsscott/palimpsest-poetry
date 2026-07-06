# cran-comments.md

## Submission

This is a new release (0.1.0).

## Test environments

* local macOS 26.5.2, R 4.6.1
* win-builder (devel and release) via `devtools::check_win_devel()`
  and `devtools::check_win_release()`

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Downstream dependencies

None. This is a new package with no reverse dependencies.

## Notes on Suggests

`epubr` is used only for reading EPUB inputs and is gated with
`requireNamespace("epubr", quietly = TRUE)` in `R/read_text.R`. All
`epubr`-dependent code paths error gracefully with an install instruction
when the package is missing, so the local checks pass under
`_R_CHECK_FORCE_SUGGESTS_=false`.
