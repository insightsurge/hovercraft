---
description: "Read before adding, changing or running a browser test or a browser helper (tests/testthat/*browser*)"
trigger: model_decision
paths:
  - "tests/**"
---

# Browser tests

The general test rules are in `tests.md`; how the helpers work is in `tests/README.md`, "Browser tests". A browser
test is the slowest kind and the only kind that can fail on one machine and pass on another, so it is the last choice.

## What gets one

- **What hovercraft itself does on a page:** its own scripts and style sheets in `inst/` (not `inst/engine/`), Shiny
  around a tip (a redraw, a module, a modal, a server message), and table widgets. Review.
- **Not how the engine draws, places, animates or closes a tip:** the engine's own tests have that. Not what Chrome,
  Shiny or a widget does alone. Review.
- **A new setting is a row in `test-looks-browser.R`,** not a test: one value read from one tip. Review.
- **One test for one behaviour, on the hosts whose code differs.** DT and reactable have code of their own in
  `table.js`; a second DT table, a second preset or a second colour does not. Review.
- **The number of tests has a limit** (`browser_test_limit`). Raise it only with the reason in the pull request.
  `test-helper-browser-support.R`.

## How it is written

- **Start a file with `skip_if_no_browser()`** (extra packages: `skip_if_no_browser(c("DT", "reactable"))`).
  `test-helper-browser-support.R`.
- **Say what, not how.** A test calls the page's functions (`page$wait_for("#go")`, `page$text("<pin>")`); JavaScript
  in a test is only for what no function covers. Look in `tests/README.md` before writing one. The common ones written
  out by hand fail in `test-helper-browser-support.R`.
- **A function two files need goes in the helpers,** with a test of its own when it can say yes by mistake. Two files
  that hold the same function fail in `test-helper-browser-support.R`. Same name, different job: leave both.
- **Nothing depends on the machine.** No wall-clock time, and no number that fonts decide: a width, a line count, which
  corner or side is nearer. Compare two things on one page, or read what the engine says. Times:
  `test-helper-browser-support.R`; the rest: review.
- **The page's clock runs ten times faster** (`page_clock`), so a step that must come before a timer fails every time
  and not once in twenty. `real_time = TRUE` only for input whose timing Chrome sets itself, such as a tap, with a
  comment. `test-helper-browser-support.R`.
- **Wait for the state the next line needs,** with a named wait, `until =` or `page$wait_until()`; each fails the test
  by itself, so no `expect_true()` goes around it. Never for a moment that can pass unseen: after a redraw under a
  resting pointer the new tip opens as the old one goes, so wait for the new tip, not for "no tip". A short-lived state
  is recorded in the page while it happens. Review.
- **`page$hold()` only for "nothing happens",** with a comment that says what must not.
  `test-helper-browser-support.R`.
- **Leave no focus and no pointer behind that the next step has to fight:** a pinned tip gives the focus back to its
  item when it closes, and the item's hint then opens and stays. Review.
- **No "starts" and no "no console error" test:** `local_page()` checks both for every page.
  `test-helper-browser-support.R`.
- **Click what Shiny can redraw with `page$click_now()`.** Review.
- **A failure says what was there,** not only that something was wrong: compare the words, not a count of them. Review.

## Before the pull request

- Run the file you changed alone, and twice. After a change to a `helper-browser*.R`, run every browser test.
- A pull request runs the browser tests on Ubuntu only. Start `full-tests` by hand on the branch when the change
  touches a `helper-browser*.R` or many browser files, and wait for macOS and Windows.
