## Submission
This is a minor release (0.1.6 to 0.2.0). It fixes several bugs in the model
calculations and data input, replaces `class(x) == "..."` comparisons with
`inherits()`, `is.numeric()` and `is.character()`, updates ggplot2 calls for
the `linewidth` aesthetic, and adds a testthat test suite. See NEWS.md for
details.

## Test environments
- Windows 11, R 4.6.0 (local)
- win-builder: R-devel and R-release
- GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)

## R CMD check results
0 errors | 0 warnings | 0 notes

## Reverse dependencies
There are no reverse dependencies on CRAN.
