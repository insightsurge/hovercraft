## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

* Local: macOS 26.6 (Apple silicon), R 4.6.1 patched, `R CMD check --as-cran`: 0 errors, 0 warnings, 1 note (the local
  HTML Tidy is too old to validate the manual; the incoming check was run offline). The whole check took 71 s and the
  tests 18 s.

## About the package

hovercraft puts a tip on any HTML tag in a 'shiny' app or a 'Quarto' page: plain text, or a named template filled in
from one record, such as a row of a table. The tips are drawn by an unminified JavaScript file and a stylesheet in
`inst/engine/www/`, written for the package and built from its source files by concatenation; `inst/COPYRIGHTS` lists the
copyright holder and the licence and says where that source lives. No third-party code ships, and nothing is minified or
obfuscated.

## Notes for the reviewer

* The check flags "Themeable" and "Tooltips" in the Title as possibly misspelled. Both are English words.
* Tests that drive a browser (Chrome through 'chromote'), snapshot tests, the extended tests and the one that starts a
  Shiny app are skipped on CRAN; they run on GitHub Actions. About 3,000 tests run on CRAN.
* Nothing is written outside `tempdir()`, and no network is used.
* The `URL` field lists the package website and the repository.

## Reverse dependencies

This is a new package, so there are no reverse dependencies.
