# Tests

How the tests run, the test kinds and the browser helpers: `tests/README.md`. The rules, each with what checks it:

- **One test file per R file** (`R/clean.R` in `test-clean.R`), testthat 3rd edition, made-up data. Review.
- **Every new behaviour and every fixed bug gets a test;** for a bug, it fails before the fix. Review: say in the pull
  request that you saw it fail.
- **Every R line you add is run by a test,** and coverage stays above the limit in `DESCRIPTION`
  (`Config/quality-gate/coverage`). Gate `tests`. `# nocov` only for a line no test can reach, with a comment saying
  why.
- **Don't change or delete an existing test to make it pass.** If a test is wrong, say so and ask. Review.
- **No network or files outside `tempdir()`** in plain tests; clean up with `withr::local_*()`. A test that needs a
  `Suggests` package starts with `skip_if_not_installed("pkg")`. The `nosuggests` job.
- **Snapshots** in `tests/testthat/_snaps/` are committed; accept a changed one only on purpose, and say so in the pull
  request. CI fails on a new or changed snapshot it was not given.
- **A test that defines or reads templates** (`tip_define()`, `tip_known()`) starts with `tip_reset()` and defers one.
  Files run in any order (CI).
- **The engine's shared cases** (`inst/engine/placeholders.json`) hold the R placeholder parser to the engine; a new
  rule needs a case there first, in the engine's source. `test-placeholders.R`.

## Browser tests

- **Start a file with `skip_if_no_browser()`** (extra packages: `skip_if_no_browser(c("DT", "reactable"))`; a file-only
  skip such as `skip_if_no_bench()` goes under it), and build pages and apps with the shared helpers in
  `helper-browser.R`: `local_page()`, `start_app()`, `page_file()`, `place()` and the page's named waits. Never start a
  Chrome or copy a helper into a file. Only a server that is not a Shiny app starts with `callr::r_bg()` and
  `wait_for_app()`, stopped with `withr::defer(app$kill())` right after it starts. Review.
- **No fixed sleeps.** Wait for the signal the test needs, inside `expect_true()`: `page$wait_until()`, the named
  waits, or `until =` on `press()`, `click()`, `click_now()` and `click_id()`. `settle()` only says nothing changed for
  a moment. `page$hold()` (or `wait = 0.6`, `0.7`) is for what no signal can tell, that nothing happens or that the
  engine's own timer ran out, with a comment saying which. `test-helper-browser-support.R` fails, listing `file:line`,
  where an action is read with no wait in between; `test-helper-browser-waits-browser.R` tests that the waits fail.
- **One wait limit,** `browser_timeout` (30 s); no wait has a shorter one of its own. `helper-browser.R`.
- **`hover()` fails when the element's own hint does not open;** pass `opens = FALSE` where none is expected, and wait
  for what a closing tip changes before reading it. `helper-browser.R`.
- **Click what Shiny can redraw with `page$click_now()`.** Review.
- **Test only what hovercraft handles:** a hover, a key, a click, a tap, a resize, a Shiny input. Not what the browser
  does alone (a middle click, a pinch, a rotation). Review.
- **Each file runs on its own,** in parallel and in any order; run one browser run at a time on your computer, or the
  waits look flaky. CI.
- **A short-lived state** (loading, a flash) is recorded in the page or held by the test, never polled after an
  action; an app's own `Sys.sleep()` is not a state to wait for. Review.
- **A frame-by-frame comparison** allows one dropped frame and puts the worst frames in its failure message; don't
  widen a number to pass. Review.
