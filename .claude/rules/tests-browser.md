---
paths:
  - "tests/**"
---

# Browser tests

The general test rules are in `tests.md`.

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
- **Every wait's answer is checked:** inside `expect_true()`, an `if`, an assignment or a helper's last line (its caller
  checks it), or as `until =`. An unchecked wait runs out its 30 s when its signal never comes and the test goes on.
  `test-helper-browser-support.R`.
- **Input goes through the page's helpers,** which bring the tab to the front (Chrome slows a tab behind another).
  Raw `page$session$Input` only for input they don't cover, right after `page$front()`. `test-helper-browser-support.R`.
- **One wait limit,** `browser_timeout` (30 s); no wait has a shorter one of its own, except `hover()`'s wait for the
  tip it leaves (0.2 s) and `test-pin-browser.R`'s "drops the button at once", each with a comment. `helper-browser.R`.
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
