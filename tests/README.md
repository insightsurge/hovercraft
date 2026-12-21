# Tests

Tests live in `tests/testthat/`, one file per topic, named `test-<topic>.R`. Run them all with `devtools::test()`, or
in RStudio choose Build, then Test Package. Learn more: <https://r-pkgs.org/testing-basics.html>.

## Test file kinds

Most tests go in a plain `test-<topic>.R` file and run everywhere. Some tests can't run everywhere, so
they go in a file whose name ends in a kind. The examples next to each are in `tests/testthat/`:

| File name ends in | What it is for | Example | Runs in |
| --- | --- | --- | --- |
| `.R` (plain) | What R decides: arguments, errors and warnings, the attributes, JSON and CSS a function writes, what it reads from the engine contract | `test-tip.R` | `r-cmd-check`, `coverage`, `full-tests`, `r-cmd-check-extended` |
| `-snap.R` | Text a person reads: messages, printed output, the HTML a function writes, saved in `_snaps/` (`expect_snapshot()`) and compared on later runs | `test-tip-snap.R` | `full-tests` |
| `-browser.R` | What only a page shows: the hovercraft tip engine and the package's scripts acting on that markup (a hover, a key, a click, a Shiny input, a layout), in Chrome (chromote) | `test-pin-browser.R` | `full-tests` |
| `-extended.R` | Sweeps over every combination (every section and choice of the book), too slow to run on CRAN | `test-book-extended.R` | `coverage`, `full-tests`, `r-cmd-check-extended` |

`full-tests` runs every kind; it fails when a test fails, when no test runs at all, and when a test skips because it
was told it is on CRAN. CRAN skips every kind but the plain one. Snapshot tests skip on CRAN by themselves; start each
other file, or each test in it, with a skip line, so it skips there too:

```r
skip_if_no_browser()                                              # -browser.R files (skips on CRAN and without Chrome)
skip_if_not(identical(Sys.getenv("EXTENDED_TESTS"), "true"), "an extended test")   # -extended.R files
```

## Which kind a test goes in, and what is not worth one

Put a test in the cheapest kind that can fail for the bug it guards. A plain test runs in milliseconds; a browser test
takes a second or more and can be slowed by a busy machine, so it holds only what no plain test can see.

- **R decides it:** a plain test. That a function writes an attribute, a class or a CSS variable is a plain test; that
  the engine then draws the tip with it is a browser test.
- **A page shows it:** a browser test, one behaviour per test, on a page or app that the tests of one `describe()`
  share.
- **A sweep over every case:** an extended test, or a browser test that covers a few cases picked to differ.
- **Not worth a test:** what R, htmltools, Shiny or the browser does on its own (escaping, a middle click, a pinch); a
  value the engine contract declares (read it with `tip_contract()` or `tip_size_field()` instead of typing it again);
  a behaviour a cheaper kind already proves. An action repeated in a test (draws, hovers, sweeps) repeats as often as
  what the test checks needs, and a comment says why that number.

## On your computer

`devtools::test()` runs the plain, snapshot and browser tests. The extended ones run too when `EXTENDED_TESTS` is
`true`: the package's `.Renviron` sets it when one of your checks runs them in CI. `.Renviron` is kept out of git, so a
fresh clone doesn't have it; to run the extended tests there, add the line `EXTENDED_TESTS=true` to a `.Renviron` in
the package's folder, or run:

```r
Sys.setenv(EXTENDED_TESTS = "true")
devtools::test()
```

To run one file or a few: `devtools::test(filter = "pin-browser|pin-fields")`. Test files run in two processes
(`Config/testthat/parallel` in `DESCRIPTION`), and the slowest files start first (`Config/testthat/start-first`), so no
long file ends a run alone. Run one browser run at a time on your computer: two at once slow each other's pages down,
and the waits look flaky.

When a snapshot changes on purpose, accept the new one with `testthat::snapshot_accept()`, or look first with
`testthat::snapshot_review()`. Commit the files in `tests/testthat/_snaps/`: CI compares with them, and refuses to
create a missing one.

## Browser tests

`helper-browser.R` starts one headless Chrome per test process and `local_page()` opens a tab in it, so a test never
waits for a Chrome to start. A Chrome that has died is replaced (twice at most per run). A file starts with
`skip_if_no_browser()` (extra packages as `skip_if_no_browser("DT")`). `page_file()` and `place()` build a small static
page; an app under test starts with `start_app()` (its `make` function builds the app) and stops when the test ends.
One `describe()` opens one page or app and its tests share it, each leaving it as it found it (no tip open, the pointer
away). Each test file must run on its own, as files run in parallel and in any order.

**Waiting.** Every wait has one limit, `browser_timeout` (30 seconds), and returns as soon as its signal arrives.

- Wait for the signal the next line needs, and check the answer: `expect_true(page$wait_until(...))`, a named wait
  (`wait_open()`, `wait_closed()`, `wait_pinned()`, `wait_unpinned()`, `wait_shown()`, `wait_connected()`,
  `wait_pin_button()`, `wait_text()`, `wait_reported()`), or `until =` on `press()`, `click()`, `click_now()` and
  `click_id()`, which fails the test when the expression never holds. A wait whose answer nobody checks runs out its
  whole limit when its signal never comes, and the test goes on as if it had come.
- `page$settle()` says only that nothing changed for a moment, not that a change happened: use it before measuring a
  page that may still be drawing, never as the signal of an action.
- `page$hold()` (or `wait =` on `press()` and `click()`) is for what no signal can tell: that nothing happens, or that
  the engine's own timer ran out. A comment says which.
- A short-lived state (loading, a flash) is recorded in the page while it happens, never polled for afterwards. For a
  Shiny round trip that changes nothing you can see, count `shiny:idle` events before the action and wait for the count
  to rise.
- `page$hover()` fails the test when the element's own hint does not open; pass `opens = FALSE` where none is expected.

**Input.** Act through the page's helpers (`hover()`, `click()`, `click_now()`, `click_id()`, `press()`, `type()`,
`pin_key()`, `mouse()`, `touch_tap()`): each brings its tab to the front first, since Chrome slows a tab that is behind
another one and its waits then run late. Click anything Shiny can redraw with `page$click_now()`, which finds and
clicks in one step in the page. For input the helpers do not cover (a touch scroll, a drag), `page$session` is the
tab's chromote session: call `page$front()` before using it. After a `page$mouse()` click, wait for its change yourself.

**Names and readers.** A test never types an engine attribute: `with_attrs("[<attr:id>]")` fills the name in a selector
or script, and `attr_args(preset = "sober")` names tag attributes (`helper-attributes.R`). The page also has the readers
`rect()`, `centre()`, `reported()`, `shown()` and `problems()` (errors on the console; `local_page(warnings = TRUE)`
keeps warnings too, read with `warnings()`).

**What checks this.** `test-helper-browser-support.R` reads every browser file and fails where a wait's answer is not
checked, where an action is read with no wait in between, and where raw input skips `page$front()`;
`test-helper-browser-waits-browser.R` tests the failures of the waits themselves.

The test bench in `apps/testbench/` holds the Shiny-practice and behaviour scenarios in one app. Start it in a test with
`start_bench()` and open one tab with `bench_page(bench, "<tab>")` (`helper-bench.R`); its README says how to run it by
hand. The behaviour scenarios are tested in `test-bench-<tab>-browser.R`, with `helper-bench-scenarios.R`; each ends
with `expect_bench_clean()` (no tip left open, no `inert` or locked scroll, nothing on the console).
The bench's scripts and styles (`apps/testbench/www`) are checked with `biome ci .`; the quality gate and CI check only
`inst/` until launchR's Biome step is widened.

## Where a run spends its time

A whole run takes about ten minutes on two processes, nearly all of it in the browser files, and nearly all of that is
waiting: the engine's open delay, Shiny round trips, holds. To see which files and tests are slow, read the per-file
times testthat prints, or the slowest files in the `full-tests` report on a pull request. To see which waits are slow,
set `HOVERCRAFT_TEST_WAIT_LOG` to a file path before a run: each wait that takes more than a second or runs out its
limit, each hold and each `settle()` adds a line with its seconds and the test file and line that called it.
