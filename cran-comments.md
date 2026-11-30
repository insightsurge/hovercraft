## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

* Local: macOS 26.6 (Apple silicon), R 4.6.1 patched, `R CMD check --as-cran`: 0 errors, 0 warnings, 0 notes (the
  incoming check was run offline, so the new-submission note shows only on win-builder). The whole check took about 80 s
  and the tests 18 s.
* GitHub Actions, `R CMD check --as-cran`: macOS and Windows with R release; Ubuntu with R devel, release, the previous
  release and 4.4 (the oldest version in `Depends`). 0 errors, 0 warnings, 0 notes on each. The tests took 25 to 50 s.
* win-builder, R devel (2026-11-17 r90926): 0 errors, 0 warnings, 1 note (the new-submission note, with the two words
  below). The check took 103 s.
* win-builder, R release (4.6.2): the same result. The check took 97 s.
* win-builder, R oldrel (4.5.3): the same result. The check took 110 s.
* On win-builder 3,000 tests passed, none failed and 112 skipped (see below).
* mac-builder was not available on the day (its upload service answered with HTTP 502 on every try). macOS is covered by
  the local check and by GitHub Actions.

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
