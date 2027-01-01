---
description: "How tests are written, and what is worth one"
trigger: always_on
---

# Tests

How the tests run, the test kinds and the browser helpers: `tests/README.md`. The rules, each with what checks it:

- **The cheapest kind that can fail:** what R decides is a plain test; a browser test holds only what a page shows; a
  sweep over every case is extended. No test for what R, htmltools, Shiny or the browser does alone, or for a value
  the engine contract declares (read it instead). A repeated action repeats as often as the check needs, with a
  comment saying why. `tests/README.md`. Review.
- **Before you add a test, name the line that could break,** in `R/` or `inst/`, and the test that would notice today.
  When there is one, extend it or leave it. When there is none, break the line, see the new test fail, and put the line
  back. Say in the pull request which line it was. Review.
- **Each test stands alone:** it sets up what it needs, does not count on what the test before it did, and passes when
  it is the only one that runs. Review.
- **One test file per R file** (`R/clean.R` in `test-clean.R`), testthat 3rd edition, made-up data. Exceptions, named by
  topic: browser files (`test-pins-browser.R`), the bench (`test-bench-<tab>-browser.R`) and the tests of the helpers
  themselves (`test-helper-*.R`). Review.
- **Every new behaviour and every fixed bug gets a test;** for a bug, it fails before the fix. Review: say in the pull
  request that you saw it fail.
- **Every R line you add is run by a test,** and coverage stays above the limit in `DESCRIPTION`
  (`Config/quality-gate/coverage`). Gate `tests`. `# nocov` only for a line no test can reach, with a comment saying
  why.
- **Don't change or delete an existing test to make it pass.** If a test is wrong, say so and ask. Review.
- **A test that fails now and then has a cause: find it before you touch it.** Make it fail every time (a slower
  Chrome, a pause before the step, other fonts, the test alone, the test after another), then fix that cause in the
  test, the helper or the package. Never a retry, a longer limit, a wider number or a skip. If two other tests already
  cover it, say which, and remove it. Review.
- **No network or files outside `tempdir()`** in plain tests; clean up with `withr::local_*()`. A test that needs a
  `Suggests` package starts with `skip_if_not_installed("pkg")`. The `nosuggests` job.
- **Snapshots** in `tests/testthat/_snaps/` are committed; accept a changed one only on purpose, and say so in the pull
  request. CI fails on a new or changed snapshot it was not given.
- **A test that defines or reads templates** (`tip_define()`, `known_templates()`) starts with `reset_templates()` and
  defers one. Files run in any order (CI).
- **The engine's shared cases** (`inst/engine/placeholders.json`) hold the R placeholder parser to the engine; a new
  rule needs a case there first, in the engine's source. `test-placeholders.R`.
