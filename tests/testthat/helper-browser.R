# One headless Chrome per test process, shared by every browser test: each test opens its own tab (a ChromoteSession) in
# it. Starting a Chrome for every test was the main cause of flaky runs: a slow start (a busy machine, a CI runner)
# failed the test with a chromote start-up timeout that passed when the test ran alone. testthat runs the test files in
# worker processes (`Config/testthat/parallel`), and each process loads this file, so each has its own Chrome, its own
# restart count and its own close at the end.
test_browser_env <- new.env(parent = emptyenv())
test_browser_env$restarts <- 0L

# How many times a run replaces a dead Chrome. A Chrome that keeps dying (memory, a broken install) would fail every
# later test with "Chromote has been closed."; after this many replacements the browser tests skip with a message.
chrome_restart_limit <- 2L

# Milliseconds any browser test waits for a signal (a DOM state, an input value, a page load) before it fails. One
# generous limit for every wait: a wait that passes returns as soon as its signal arrives, so a long limit costs nothing
# on a fast machine. Never sleep for a fixed time instead: wait for the signal.
browser_timeout <- 30000

# The limit, in seconds, of every wait. Only a test of the helpers' own failure paths shortens it, with
# `withr::local_options(hovercraft.browser_wait = 1)`.
browser_wait <- function() getOption("hovercraft.browser_wait", browser_timeout / 1000)

# The first line of every -browser.R file: skips the file on CRAN, without Chrome, or without a package the browser
# tests need (Shiny and the packages that run an app in the background), plus the `pkgs` this file uses (`"DT"`). A skip
# that is only this file's own (the test bench's folder) goes on the next line.
skip_if_no_browser <- function(pkgs = character()) {
  testthat::skip_on_cran()
  for (pkg in c("chromote", "shiny", "bslib", "callr", "httpuv", "pkgload", "withr", pkgs)) {
    testthat::skip_if_not_installed(pkg)
  }
  testthat::skip_if(is.null(chromote::find_chrome()), "No Chrome on this machine")
}

# The Chrome shared by the tests: the running one, or a new one when its process has ended. It skips the calling test
# first on CRAN or without Chrome, so no test starts a Chrome there.
test_browser <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("chromote")
  testthat::skip_if(is.null(chromote::find_chrome()), "No Chrome on this machine")
  browser <- test_browser_env$browser
  if (!is.null(browser)) {
    problem <- chrome_problem(browser)
    if (is.null(problem)) {
      return(browser)
    }
    chrome_count_restart(problem)
    chrome_close(browser)
  }
  test_browser_env$browser <- chrome_start()
}

# Why `browser` cannot be used (a sentence), or NULL when it can.
chrome_problem <- function(browser) {
  if (!browser$is_alive()) {
    return("its process has ended")
  }
  tryCatch(
    {
      browser$check_active()
      NULL
    },
    error = function(e) conditionMessage(e)
  )
}

# Count one replacement of the Chrome, or skip the calling test when the run has used its replacements up.
chrome_count_restart <- function(problem) {
  if (test_browser_env$restarts >= chrome_restart_limit) {
    testthat::skip(paste0(
      "The shared Chrome stopped (",
      problem,
      ") after ",
      chrome_restart_limit,
      " restarts in this run; the remaining browser tests are skipped."
    ))
  }
  test_browser_env$restarts <- test_browser_env$restarts + 1L
  cli::cli_alert_warning(
    "The shared Chrome stopped ({problem}); starting a new one (restart {test_browser_env$restarts} of {chrome_restart_limit})."
  )
  invisible()
}

# Keeps a Mac's display on until this R process ends, so that a long run left alone does not put it to sleep (#527). A
# display that is already off stays off, which a Chrome started after it copes with.
keep_display_on <- function() {
  if (identical(Sys.info()[["sysname"]], "Darwin") && !isTRUE(test_browser_env$display_on)) {
    system2("caffeinate", c("-d", "-w", Sys.getpid()), wait = FALSE)
    test_browser_env$display_on <- TRUE
  }
  invisible()
}

# Start a Chrome and close it when the test process ends. Its profile is in tempdir(), so R removes it with the session
# (chromote's own keeps its profile in the user's Application Support folder), and so are Chrome's temporary files: it
# keeps them in TMPDIR and leaves folders behind, which R CMD check reports as a NOTE about the system temp directory.
# Starting Chrome can take longer than chromote's default 10 seconds on a slow runner, hence the longer timeout.
# `--disable-backgrounding-occluded-windows`: when the screen goes to sleep (a long local run left alone), Chrome counts
# its window as covered and marks every open tab hidden, which stops its animation frames: an open tab's tips never
# finish moving, and every wait after that fails until the tab closes (#409). Tabs are never covered in these tests on
# purpose, so nothing is lost. It is not enough on its own: a tab behind another one then no longer becomes hidden (#527),
# so on a Mac the display also stays on; see `keep_display_on()`.
chrome_start <- function() {
  keep_display_on()
  tmp <- file.path(tempdir(), "chrome-tmp")
  dir.create(tmp, showWarnings = FALSE)
  profile <- tempfile("hovercraft-chrome-")
  browser <- withr::with_options(
    list(chromote.timeout = 60),
    withr::with_envvar(
      c(TMPDIR = tmp),
      chromote::Chromote$new(
        browser = chromote::Chrome$new(
          args = c(
            chromote::default_chrome_args(),
            "--disable-backgrounding-occluded-windows",
            "--disable-background-timer-throttling",
            "--disable-renderer-backgrounding",
            paste0("--user-data-dir=", profile)
          )
        )
      )
    )
  )
  # Pages opened from this browser inherit the limit, in seconds, for navigation and page commands.
  browser$default_timeout <- browser_timeout / 1000
  withr::defer(chrome_close(browser), envir = testthat::teardown_env())
  browser
}

# Close a Chrome; safe when its process has gone, and an error here must not replace the error that ended the run.
chrome_close <- function(browser) {
  tryCatch(browser$close(), error = function(e) NULL)
  invisible()
}

# Polls `check()` every `poll` seconds until it is true on `holds` polls in a row, and says so; false when `seconds`
# pass first. The answer is what the polls saw, never a fresh look after the loop: a page that is true for one poll and
# changes before a last check would otherwise fail a test at once ("waited 0.1 s of 30 s", #128), and a condition that
# flickers true while the page is still changing would pass before the page has settled. The short pause is the polling
# interval, not a fixed wait.
wait_polls <- function(check, seconds, poll = 0.05, holds = 2L) {
  deadline <- Sys.time() + seconds
  run <- 0L
  repeat {
    run <- if (isTRUE(check())) run + 1L else 0L
    if (run >= holds) {
      return(TRUE)
    }
    if (Sys.time() >= deadline) {
      return(FALSE)
    }
    Sys.sleep(poll)
  }
}

# The page's clock runs this many times faster than the wall's, so no test waits for a real delay (the hint's 300 ms, a
# fade, a glide). It also takes a slow machine out of the result: a test that only passes when its next step comes
# before one of the engine's timers fails here every time, not once in twenty runs on a busy runner.
page_clock <- 10

# Makes every `setTimeout()` of a page run on that clock. Timers keep their order, which is what `page$hold()` rests on.
# What a helper waits for outside the page (Shiny's server, a limit) is on the wall's clock: `testWallTimeout()`.
fast_timers <- function(rate) {
  sprintf(
    paste0(
      "(() => { const wall = window.setTimeout; window.testWallTimeout = (run, ms) => wall(run, ms);",
      " window.setTimeout = (run, ms, ...rest) => wall(run, (Number(ms) || 0) / %s, ...rest); })()"
    ),
    rate
  )
}

# Opens a page (an HTML file or a URL) in a new tab of the shared Chrome and gives a small set of helpers. The tab is
# closed when the calling test ends, pass or fail. `warnings = TRUE` records the console's warnings too, which
# `page$warnings()` returns (`page$problems()` has the errors, whatever this says).
local_page <- function(
  html_file,
  env = parent.frame(),
  init = NULL,
  warnings = FALSE,
  real_time = FALSE,
  connects = TRUE
) {
  session <- chromote::ChromoteSession$new(parent = test_browser(), width = 900, height = 700)
  # Every tab counts as focused and on show, also one behind another: Chrome stops the frames of a hidden tab.
  session$Emulation$setFocusEmulationEnabled(enabled = TRUE)
  session$Page$enable()
  if (!real_time) {
    session$Animation$enable()
    session$Animation$setPlaybackRate(playbackRate = page_clock)
    session$Page$addScriptToEvaluateOnNewDocument(source = fast_timers(page_clock))
  }
  # Motion is on by default, whatever the machine says: the macOS and Windows CI runners ask for reduced motion, and
  # the engine honours it, so no tip would animate there. Tests of the reduced case set it with `emulate()`. Chrome
  # replaces the whole list on every call, so `emulate()` sends every feature set so far, not only the new one.
  media <- list("prefers-reduced-motion" = "no-preference")
  send_media <- function() {
    features <- lapply(names(media), function(name) list(name = name, value = media[[name]]))
    session$Emulation$setEmulatedMedia(features = features)
  }
  send_media()
  # A close that fails (Chrome died meanwhile) must not hide the error that ended the test.
  withr::defer(
    tryCatch(if (session$parent$is_active()) session$close(), error = function(e) NULL),
    envir = env
  )
  # Every page ends with a clean console: an error or a script that threw, which the test did not read itself with
  # `page$problems()`, fails the test that opened the page.
  withr::defer(
    if (length(problems) > read) {
      stop(
        "The page logged errors: ",
        paste(problems[seq(read + 1L, length(problems))], collapse = " | "),
        call. = FALSE
      )
    },
    envir = env
  )
  # Leave the page first, so a page with a live connection (Shiny) is not cut off while its tab is closing.
  withr::defer(tryCatch(session$Page$navigate("about:blank", wait_ = TRUE), error = function(e) NULL), envir = env)

  problems <- character()
  read <- 0L
  warned <- character()
  session$Runtime$enable()
  session$Runtime$consoleAPICalled(callback = function(event) {
    # An argument logged as `undefined` has neither a value nor a description.
    said <- paste(
      vapply(event$args, function(a) paste(a$value %||% a$description %||% a$type, collapse = " "), ""),
      collapse = " "
    )
    if (event$type %in% c("error", "assert")) {
      problems <<- c(problems, said)
    } else if (warnings && identical(event$type, "warning")) {
      warned <<- c(warned, said)
    }
  })
  session$Runtime$exceptionThrown(callback = function(event) {
    problems <<- c(problems, event$exceptionDetails$text)
  })
  # A script that runs in every document before the page's own, to catch what happens while it loads.
  if (!is.null(init)) {
    session$Page$addScriptToEvaluateOnNewDocument(source = init)
  }
  address <- if (grepl("^https?://", html_file)) html_file else paste0("file://", normalizePath(html_file))
  went <- session$Page$navigate(address)
  # A page that cannot load (nothing listens at the address) must fail here, not as a missing element 30 s later.
  if (nzchar(went$errorText %||% "")) {
    cli::cli_abort("The page at {.url {address}} did not load: {went$errorText}.")
  }

  # Runs the JavaScript `js` in the page and gives its value. A script that throws fails the test with the page's own
  # error: read as nothing, it would show up later as a missing value with no cause (`fromJSON(NULL)`, a NULL match).
  evaluate <- function(js) {
    answer <- session$Runtime$evaluate(js, returnByValue = TRUE)
    if (!is.null(answer$exceptionDetails)) {
      thrown <- answer$exceptionDetails$exception$description %||% answer$exceptionDetails$text
      cli::cli_abort(c("A script in the page threw an error.", "x" = "{thrown}", "i" = "The script: {.code {js}}"))
    }
    answer$result$value
  }
  # The same, where a script that throws counts as not yet: a wait polls a condition that may throw until the page is
  # ready (an element that is not drawn yet).
  evaluate_or_null <- function(js) {
    answer <- session$Runtime$evaluate(js, returnByValue = TRUE)
    if (is.null(answer$exceptionDetails)) answer$result$value
  }
  # Waits until the JavaScript `js` is true in the page on two looks in a row, and fails the test, naming the condition,
  # when `seconds` (the shared limit by default) pass first: no test goes on as if a signal had come. With `fail = FALSE`
  # it answers FALSE instead.
  # The page looks by itself, every 10 ms: one question to Chrome a second instead of one for each look. An answer that
  # never comes (the page was left or reloaded meanwhile) counts as not yet.
  wait_until <- function(js, seconds = browser_wait(), fail = TRUE) {
    started <- Sys.time()
    waited <- function() as.numeric(Sys.time() - started, units = "secs")
    repeat {
      look <- sprintf(
        paste0(
          "new Promise((done) => { const end = performance.now() + %d; let held = 0;",
          " const look = () => { let now = false; try { now = (%s) === true; } catch { now = false; }",
          " held = now ? held + 1 : 0; if (held === 2) done(true); else if (performance.now() > end) done(false);",
          " else (window.testWallTimeout ?? window.setTimeout)(look, 10); }; look(); })"
        ),
        as.integer(1000 * max(0.02, min(1, seconds - waited()))),
        js
      )
      held <- tryCatch(
        session$Runtime$evaluate(look, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = browser_wait() + 10),
        error = function(e) NULL
      )
      if (
        !is.null(held$exceptionDetails) && grepl("SyntaxError", held$exceptionDetails$exception$description %||% "")
      ) {
        cli::cli_abort("The page cannot read this condition: {.code {js}}.")
      }
      if (isTRUE(held$result$value)) {
        return(TRUE)
      }
      if (waited() >= seconds) {
        if (fail) {
          cli::cli_abort("Waited {seconds} s and this never held in the page: {.code {js}}.")
        }
        return(FALSE)
      }
      if (is.null(held$result$value)) Sys.sleep(0.05) # the page is between two documents
    }
  }
  # Nothing is read from a page whose scripts are still loading.
  wait_until("document.readyState === 'complete'")
  # A Shiny page is ready once it has connected: no test needs to say so.
  if (connects && grepl("^https?://", address)) {
    wait_until("!window.Shiny || window.Shiny.shinyapp?.isConnected?.() === true")
  }
  # The `until =` of an action: waits until the JavaScript `until` is true in the page and fails the test, naming the
  # action and the expression, when it never is. A test that acts and then reads must wait for the change it caused:
  # `settle()` is not that signal, it only says nothing changed for a moment, and a change that starts late (a Shiny
  # round trip, the engine's timer) is not yet under way when it looks.
  wait_after <- function(action, until) {
    if (!wait_until(until, fail = FALSE)) {
      cli::cli_abort("{action}: {until} did not hold within {browser_wait()} s.")
    }
    invisible()
  }
  # Waits until the page has gone quiet: nothing in the DOM changed for `quiet` seconds, Shiny is not busy and no
  # transition or animation that has an end is running, no tip is still drawing its join line (its entrance comes after
  # the line), and no DT table is loading and the window has stopped scrolling.
  # Use it where a test acted on the page (a redraw, a scroll, a re-sort) and must not read it before the change has
  # landed. A page that never goes quiet within the shared limit fails the test, saying what kept it busy.
  settle <- function(quiet = 0.1) {
    js <- sprintf(
      "new Promise((resolve) => {
        const after = window.testWallTimeout ?? window.setTimeout;
        let timer;
        let why = 'nothing';
        const name = (n) => n?.nodeType === 1 ? n.tagName.toLowerCase() + (n.id ? '#' + n.id : '') +
          (typeof n.className === 'string' && n.className ? '.' + n.className.trim().split(/\\s+/).join('.') : '') : 'text';
        const busy = () => {
          if (document.documentElement.classList.contains('shiny-busy')) return 'Shiny was busy';
          if ([...document.querySelectorAll('.dataTables_processing, .dt-processing')].some((n) => getComputedStyle(n).display !== 'none')) {
            return 'a DT table was loading';
          }
          // A tip's entrance starts only after its join line has drawn, on a later frame (see hover()).
          if (document.querySelector('[data-join-drawing]')) return 'a tip was drawing its join line';
          const running = document.getAnimations().find((a) => a.playState === 'running' &&
            a.effect?.getComputedTiming().iterations !== Infinity);
          return running ? 'an animation ran on ' + name(running.effect?.target) : null;
        };
        let where = window.scrollX + ',' + window.scrollY;
        const done = (ok) => { clearTimeout(timer); clearTimeout(limit); observer.disconnect(); resolve({ ok, why }); };
        const check = () => {
          // A smooth scroll changes neither the DOM nor an animation: the position tells.
          const now = window.scrollX + ',' + window.scrollY;
          const busyNow = busy();
          if (busyNow || now !== where) { why = busyNow ?? 'the window was scrolling'; where = now; arm(); } else done(true);
        };
        const arm = () => { clearTimeout(timer); timer = after(check, %d); };
        const observer = new MutationObserver((changes) => { why = 'the page kept changing at ' + name(changes[0].target); arm(); });
        observer.observe(document, { subtree: true, childList: true, attributes: true, characterData: true });
        const limit = after(() => done(false), %d);
        arm();
      })",
      as.integer(quiet * 1000),
      as.integer(browser_wait() * 1000)
    )
    answer <- session$Runtime$evaluate(js, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = browser_wait() + 10)
    quiet_now <- answer$result$value
    if (!isTRUE(quiet_now$ok)) {
      cli::cli_abort(
        "The page did not go quiet within {browser_wait()} s: {quiet_now$why %||% 'no answer from the page'}."
      )
    }
    invisible(TRUE)
  }
  # Clicks the element `selector` names, found and clicked in one step in the page, as a person's click is. Use it for
  # anything Shiny can redraw: a click by pointer position takes two steps (read the box, then press there), and a
  # redraw between them lands the press on whatever moved in. A selector that matches nothing fails the test. `until` is
  # a JavaScript expression the test waits for after the click (the change the click causes); it fails when it never
  # holds.
  click_now <- function(selector, until = NULL) {
    found <- evaluate(sprintf(
      "(() => { const node = document.querySelector(%s); if (node) node.click(); return node !== null; })()",
      jsonlite::toJSON(selector, auto_unbox = TRUE)
    ))
    if (!isTRUE(found)) {
      cli::cli_abort("No element matches {.val {selector}}.")
    }
    if (!is.null(until)) {
      wait_after(sprintf("clicked %s", selector), until)
    }
    invisible()
  }
  # Waits until a tip is on show. Pinned tips count too.
  wait_open <- function() {
    wait_until(sprintf("document.querySelector('.%s:not([hidden])') !== null", engine_names()$css))
  }
  # Waits until no hint is on show (a pinned tip stays: it needs a click away or Escape).
  wait_closed <- function() {
    wait_until(sprintf("document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])') === null", engine_names()$css))
  }
  # Waits until Shiny has connected to its server.
  wait_connected <- function(fail = TRUE) {
    wait_until("window.Shiny?.shinyapp?.isConnected?.() === true", fail = fail)
  }
  # Waits until the hint on show has its Pin button.
  wait_pin_button <- function() {
    wait_until("document.querySelector('.hc-tip:not(.hc-tip-pin):not([hidden]) .hc-tip-handle') !== null")
  }
  # Waits until the text of the element with this id matches the regular expression `pattern`: an output of the app
  # under test that reports what the server heard.
  wait_text <- function(id, pattern) {
    wait_until(sprintf(
      "new RegExp(%s).test(document.getElementById(%s)?.textContent ?? '')",
      jsonlite::toJSON(pattern, auto_unbox = TRUE),
      jsonlite::toJSON(id, auto_unbox = TRUE)
    ))
  }
  # The app's `#seen` output holds a JSON object of what the server heard: `reported(name)` reads one of its fields,
  # `wait_reported(name, test)` waits until the JavaScript `test` is true of it (as `v`).
  reported <- function(name) {
    all <- jsonlite::fromJSON(evaluate("document.getElementById('seen').textContent"), simplifyVector = FALSE)
    all[[name]]
  }
  wait_reported <- function(name, test) {
    wait_until(sprintf(
      "(() => { try { const v = JSON.parse(document.getElementById('seen').textContent)[%s]; return !!(%s); } catch (e) { return false; } })()",
      jsonlite::toJSON(name, auto_unbox = TRUE),
      test
    ))
  }
  # Waits until a pinned tip is on show; `wait_unpinned()` until none is (a hint may still be on show).
  wait_pinned <- function() {
    wait_until(sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", engine_names()$css))
  }
  wait_unpinned <- function() {
    wait_until(sprintf("document.querySelector('.%s-pin:not([hidden])') === null", engine_names()$css))
  }
  # Waits until the tips on show (hints and pins) have exactly these words, in page order: `wait_shown("Owls: 7 wins")`,
  # or `wait_shown()` for none. Use it where a test read `press()` or `click()`'s answer after a hold.
  wait_shown <- function(texts = character()) {
    wait_until(sprintf(
      "JSON.stringify([...document.querySelectorAll('.%s')].filter((t) => !t.hidden).map((t) => t.textContent)) === %s",
      engine_names()$css,
      jsonlite::toJSON(jsonlite::toJSON(as.character(texts)), auto_unbox = TRUE)
    ))
  }
  # Waits the given seconds. Only for what a signal cannot tell: that nothing happens (a tip that must stay shut, or
  # stay open) or that the engine's own timer, its open and close delay, has run out. Say in a comment what the wait is
  # for.
  hold <- function(seconds) {
    if (seconds > 0) {
      session$Runtime$evaluate(
        sprintf("new Promise((done) => setTimeout(done, %d))", as.integer(seconds * 1000)),
        awaitPromise = TRUE
      )
    }
    invisible()
  }
  # Where the pointer goes to rest on the element `selector` names. It waits (the shared limit) for the element to be in
  # the page, since a page can still be drawing it; a selector that still matches nothing fails the test with that said,
  # as `click_now()` does, not with a JSON error from reading an empty answer.
  box_of <- function(selector) {
    wait_until(
      sprintf("document.querySelector(%s) !== null", jsonlite::toJSON(selector, auto_unbox = TRUE)),
      fail = FALSE
    )
    box <- evaluate(sprintf(
      "(() => { const n = document.querySelector(%s); if (!n) return null; const r = n.getBoundingClientRect(); return JSON.stringify([r.x + 10, r.y + r.height / 2]); })()",
      jsonlite::toJSON(selector, auto_unbox = TRUE)
    ))
    if (is.null(box)) {
      cli::cli_abort("No element matches {.val {selector}}.")
    }
    jsonlite::fromJSON(box)
  }
  # Moves the pointer onto the element, waits for the element's own hint to open and come to rest, then reads the tips
  # on show. A hint that never opens fails the test (after the shared limit) with the selector and the condition that
  # failed named; the hint of the tip the pointer left does not count. Pass `opens = FALSE` where no tip is expected to
  # open (a tag with no tip, a disabled tip, a check that nothing opens): the engine's open delay is held, and the tips
  # on show are read.
  hover <- function(selector, opens = TRUE) {
    hint_js <- sprintf("document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])') !== null", engine_names()$css)
    session$Input$dispatchMouseEvent(type = "mouseMoved", x = 890, y = 690)
    # The engine's close delay, for the tip the pointer leaves: wait until no hint is on show, for the delay at most (a
    # hint that stays, such as one a focus holds open, gives no signal).
    wait_until(sprintf("!(%s)", hint_js), 0.2, fail = FALSE)
    # A page still drawing (a table, a figure) moves the element under the pointer: aim once it has stopped.
    json <- jsonlite::toJSON(selector, auto_unbox = TRUE)
    wait_until(
      sprintf(
        paste0(
          "(() => { const r = document.querySelector(%s)?.getBoundingClientRect(); if (!r) return false;",
          " const at = [r.left, r.top, r.width, r.height].join(); const still = window.__aim === at;",
          " window.__aim = at; return still; })()"
        ),
        json
      ),
      fail = FALSE
    )
    aim <- function() {
      box <- box_of(selector)
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = box[[1]] - 2, y = box[[2]])
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = box[[1]], y = box[[2]])
      box
    }
    box <- aim()
    if (opens) {
      # The engine marks the tipped element, or the one that holds it (a table row), with its open kind: the hint on
      # show is this element's own when that mark says "hint" on it or an element around it. Read from the element the
      # selector names (the one under the pointer can be another, such as a table's scrolling layer), or from the one
      # under the pointer.
      open_attribute <- engine_attribute("open")
      own_js <- function(box) {
        sprintf(
          paste0(
            "(() => { const own = (n) => n?.closest('[%2$s]')?.getAttribute('%2$s') === 'hint';",
            " return (own(document.querySelector(%1$s)) || own(document.elementFromPoint(%3$f, %4$f))) && %5$s; })()"
          ),
          json,
          open_attribute,
          box[[1]],
          box[[2]],
          hint_js
        )
      }
      # And it has stopped moving: a test that measures the tip after `hover()` reads where it rests. A tip with a join
      # line draws the line first and starts its own entrance only when the line's animation reports it has finished,
      # which happens on the next frame the page draws. Between the two nothing is running, and on a slow runner that
      # gap outlasted the polls below, so the tip was read before its entrance started. The engine marks the tip while
      # its line draws, up to the moment its entrance starts: wait for that mark to go too.
      still_js <- paste(
        "document.querySelector('[data-join-drawing]') === null &&",
        "document.getAnimations().every((a) =>",
        "a.playState !== 'running' || a.effect.getComputedTiming().iterations === Infinity)"
      )
      seconds <- browser_wait()
      until <- Sys.time() + seconds
      repeat {
        opened <- wait_until(sprintf("(%s) && (%s)", own_js(box), still_js), 1, fail = FALSE)
        if (opened || Sys.time() > until) {
          break
        }
        # The page moved the element away from the pointer (never a tip that is late): point at it again, as a reader does.
        if (!identical(box_of(selector), box)) {
          box <- aim()
        }
      }
      if (!opened) {
        why <- if (isTRUE(evaluate(own_js(box)))) "its hint was still moving" else "no hint of its own showed"
        # Where the pointer was and what was under it: a page that moved after the box was read shows here.
        under <- evaluate(sprintf(
          paste0(
            "(() => { const at = document.elementFromPoint(%1$f, %2$f); const n = document.querySelector(%3$s);",
            " const r = n?.getBoundingClientRect(); const name = (e) => e ? e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') : 'nothing';",
            " return 'the pointer at ' + Math.round(%1$f) + ', ' + Math.round(%2$f) + ' was over ' + name(at) +",
            " (r ? '; the element is now at ' + Math.round(r.left) + ', ' + Math.round(r.top) : '; the element is gone'); })()"
          ),
          box[[1]],
          box[[2]],
          jsonlite::toJSON(selector, auto_unbox = TRUE)
        ))
        cli::cli_abort("hovered {selector}: no tip opened within {seconds} s ({why}; {under}).")
      }
    } else {
      # No tip is expected: nothing to wait for, so hold for the engine's open delay (what a tip would take to open).
      hold(0.6)
    }
    shown()
  }
  shown <- function() {
    js <- sprintf(
      "JSON.stringify([...document.querySelectorAll('.%s')].filter((t) => !t.hidden).map((t) => t.textContent))",
      engine_names()$css
    )
    jsonlite::fromJSON(evaluate(js))
  }
  # The page region `region = c(left, top, right, bottom)` in CSS pixels as a base64 PNG, for the page to read back.
  screenshot <- function(region) {
    clip <- list(
      x = region[[1]],
      y = region[[2]],
      width = region[[3]] - region[[1]],
      height = region[[4]] - region[[2]],
      scale = 2
    )
    session$Page$captureScreenshot(format = "png", clip = clip)$data
  }
  # Presses and releases a key the way a keyboard does (focus-visible follows), with Ctrl or Shift held when `ctrl` or
  # `shift` is TRUE, then holds `wait` seconds, the engine's delay, and returns the tips on show. Keep the hold where
  # the test checks that nothing happens. Where the key changes something, pass `until`, a JavaScript expression the
  # test waits for instead of holding (it fails when it never holds), or `wait = 0` where the test goes on to wait for
  # a signal itself (`wait_open()`, `wait_closed()`, `wait_until()`).
  press <- function(key, ctrl = FALSE, wait = 0.6, until = NULL, shift = FALSE) {
    codes <- c(
      Tab = 9,
      Enter = 13,
      Escape = 27,
      " " = 32,
      End = 35,
      Home = 36,
      ArrowLeft = 37,
      ArrowUp = 38,
      ArrowRight = 39,
      ArrowDown = 40
    )
    args <- list(
      key = key,
      code = if (key == " ") {
        "Space"
      } else if (nchar(key) == 1L) {
        paste0("Key", toupper(key))
      } else {
        key
      },
      windowsVirtualKeyCode = if (key %in% names(codes)) unname(codes[[key]]) else utf8ToInt(toupper(key)),
      modifiers = (if (ctrl) 2L else 0L) + (if (shift) 8L else 0L)
    )
    do.call(session$Input$dispatchKeyEvent, c(list(type = "rawKeyDown"), args))
    do.call(session$Input$dispatchKeyEvent, c(list(type = "keyUp"), args))
    # A key can open a tip, close one, move to another or do nothing: a test that expects a change waits for its signal
    # (`until`, or `wait = 0` and a wait of its own); one that expects nothing holds for the engine's delay.
    if (is.null(until)) {
      hold(wait)
    } else {
      wait_after(sprintf("pressed %s", key), until)
    }
    shown()
  }
  # Types text into the focused field, as a keyboard's text does: the page gets its input events. It waits until the
  # field holds the text; what the page does with it (a search, a filtered list) is for the test to wait for.
  type <- function(text) {
    session$Input$insertText(text = text)
    wait_after(
      sprintf("typed %s", text),
      sprintf("(document.activeElement?.value ?? '').includes(%s)", jsonlite::toJSON(text, auto_unbox = TRUE))
    )
    invisible()
  }
  # Clicks the element with this id, found and clicked in the page: `click_now()` for an id (a button the test presses).
  click_id <- function(id, until = NULL) {
    click_now(paste0("#", id), until = until)
  }
  # The box of the element `selector` names, as a list of left, top, right, bottom, width and height in CSS pixels.
  rect <- function(selector) {
    jsonlite::fromJSON(evaluate(sprintf(
      "(() => { const r = document.querySelector(%s).getBoundingClientRect(); return JSON.stringify({ left: r.left, top: r.top, right: r.right, bottom: r.bottom, width: r.width, height: r.height }); })()",
      jsonlite::toJSON(selector, auto_unbox = TRUE)
    )))
  }
  # The middle of the element's box, as c(x, y).
  centre <- function(selector) {
    box <- rect(selector)
    c((box$left + box$right) / 2, (box$top + box$bottom) / 2)
  }
  # Scrolls the element to the middle of the window, waits until the page is quiet, then hovers it (`opens` as for
  # `hover()`).
  # A page still drawing above the element (a server-side table, a figure) moves it after the scroll: wait until the
  # spot the pointer will go to is on the element itself, on two polls in a row, scrolling it back into view while it is
  # not (#244: a row on a page of seventeen tables moved 130 px down under the pointer).
  hover_in_view <- function(selector, opens = TRUE) {
    json <- jsonlite::toJSON(selector, auto_unbox = TRUE)
    evaluate(sprintf("document.querySelector(%s)?.scrollIntoView({ block: 'center', behavior: 'instant' }); 0", json))
    # A tip on show (the hint of the last hover, a pin) may cover the spot: what is under it counts.
    in_view <- sprintf(
      paste0(
        "(() => { const n = document.querySelector(%s); if (!n) return false; const r = n.getBoundingClientRect();",
        " const at = document.elementsFromPoint(r.x + 10, r.y + r.height / 2)",
        ".find((e) => !e.closest('.%s, [class*=\"hc-\"][class*=\"-strip\"]'));",
        # An element the pointer passes through (a disabled button) leaves its parent under the spot: still in view.
        " const hit = !!at && (n.contains(at) || at.contains(n));",
        " if (!hit) n.scrollIntoView({ block: 'center', behavior: 'instant' }); return hit; })()"
      ),
      json,
      engine_names()$css
    )
    if (!wait_until(in_view, fail = FALSE)) {
      cli::cli_abort("{selector} did not come to rest in view within {browser_wait()} s.")
    }
    settle(0.1)
    hover(selector, opens = opens)
  }
  # Focuses the element and presses the pin key. A table's keyboard layer gives a row its tab stop a frame after drawing
  # it, so the focus is tried until the element holds it (a button or a link takes it at once); the test fails, naming
  # the selector, when it never does. Where the test goes on to wait for the pin.
  pin_key <- function(selector) {
    wait_after(
      sprintf("focused %s for the pin key", selector),
      sprintf(
        "(() => { const n = document.querySelector(%s); if (n) n.focus(); return !!n && document.activeElement === n; })()",
        jsonlite::toJSON(selector, auto_unbox = TRUE)
      )
    )
    press("p", wait = 0)
  }
  # Rests the pointer on the element (so its tip opens, `opens` as for `hover()`), then clicks it with the mouse, holds
  # `wait` seconds and returns the tips on show. Pass `until` or `wait = 0` where the click changes something, as for
  # `press()`.
  click <- function(selector, wait = 0.7, until = NULL, opens = TRUE) {
    hover(selector, opens = opens)
    box <- box_of(selector)
    for (type in c("mousePressed", "mouseReleased")) {
      session$Input$dispatchMouseEvent(type = type, x = box[[1]], y = box[[2]], button = "left", clickCount = 1)
    }
    # A click can pin, toggle, close or do nothing: see `press()` for `wait` and `until`.
    if (is.null(until)) {
      hold(wait)
    } else {
      wait_after(sprintf("clicked %s", selector), until)
    }
    shown()
  }
  # Emulates a media feature of the reader, such as `emulate("prefers-reduced-motion", "reduce")`.
  emulate <- function(feature, value) {
    media[[feature]] <<- value
    send_media()
    invisible()
  }
  # Gives the page this size in CSS pixels, such as `resize(375, 700)` for a phone; call it again to go back. It waits
  # for the size and then until the page is quiet (`settle()`), which is not a signal that the page has reacted.
  resize <- function(width, height) {
    viewport(width, height)
    settle()
    invisible()
  }
  # Moves the pointer to a point in the page and, with `click = TRUE`, presses and releases the left button there.
  mouse <- function(x, y, click = FALSE, clicks = 1L) {
    session$Input$dispatchMouseEvent(type = "mouseMoved", x = x, y = y)
    if (click) {
      # `clicks = 2` is a double click: the second press counts 2, and the page gets two clicks and a dblclick.
      for (count in seq_len(clicks)) {
        for (type in c("mousePressed", "mouseReleased")) {
          session$Input$dispatchMouseEvent(type = type, x = x, y = y, button = "left", clickCount = count)
        }
      }
    }
    invisible()
  }
  # A finger tap at a point, with touch emulation on for the tap only: the page gets touch pointer events, then the
  # click.
  touch_tap <- function(x, y) {
    session$Emulation$setTouchEmulationEnabled(enabled = TRUE)
    session$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = x, y = y)))
    session$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list())
    invisible()
  }
  touch_off <- function() {
    session$Emulation$setTouchEmulationEnabled(enabled = FALSE)
    invisible()
  }
  # Sets the window's size, as a phone has it: `viewport(320, 640)`; `viewport(900, 700)` puts it back. It returns when
  # the page has that size; the page's own reaction (a tip placed again) is for the test to wait for.
  viewport <- function(width, height) {
    session$Emulation$setDeviceMetricsOverride(width = width, height = height, deviceScaleFactor = 1, mobile = FALSE)
    wait_after(
      sprintf("resized to %s x %s", width, height),
      sprintf("window.innerWidth === %d && window.innerHeight === %d", as.integer(width), as.integer(height))
    )
    invisible()
  }
  list(
    evaluate = evaluate,
    viewport = viewport,
    mouse = mouse,
    touch_tap = touch_tap,
    touch_off = touch_off,
    emulate = emulate,
    resize = resize,
    wait_until = wait_until,
    wait_after = wait_after,
    settle = settle,
    click_now = click_now,
    wait_open = wait_open,
    wait_closed = wait_closed,
    wait_shown = wait_shown,
    wait_pinned = wait_pinned,
    wait_unpinned = wait_unpinned,
    wait_connected = wait_connected,
    wait_pin_button = wait_pin_button,
    wait_text = wait_text,
    reported = reported,
    wait_reported = wait_reported,
    click_id = click_id,
    rect = rect,
    centre = centre,
    hover_in_view = hover_in_view,
    pin_key = pin_key,
    hold = hold,
    hover = hover,
    click = click,
    press = press,
    type = type,
    shown = shown,
    screenshot = screenshot,
    problems = function() {
      read <<- length(problems)
      problems
    },
    # The console's warnings, recorded only for a page opened with `warnings = TRUE`.
    warnings = function() warned,
    # The tab's chromote session, for input the helpers above do not cover (other mouse buttons, touch gestures).
    session = session
  )
}

# Writes `...` (HTML tags) into a page file in a temporary folder, to open with `local_page()`. The file goes when the
# calling test ends. `dir` is the body's text direction ("rtl").
page_file <- function(..., dir = NULL, .env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".html", .local_envir = .env)
  htmltools::save_html(
    htmltools::tags$html(htmltools::tags$head(), htmltools::tags$body(style = "min-height: 700px;", dir = dir, ...)),
    file
  )
  file
}

# Puts `x` at a fixed spot of a page made with `page_file()`: `place(x, "left: 40px; top: 40px;")`.
place <- function(x, style) {
  htmltools::div(style = paste("position: absolute;", style), x)
}

# Waits until the app in the background process `app` answers at `url`, for at most the shared limit; false when it
# stopped or did not answer in time. The caller stops the app when its test ends, pass or fail
# (`withr::defer(app$kill())` right after starting it), so a test that fails early does not leave its R process running
# until the whole suite ends.
wait_for_app <- function(app, url) {
  deadline <- Sys.time() + browser_timeout / 1000
  repeat {
    up <- !is.null(tryCatch(suppressWarnings(readLines(url, n = 1L)), error = function(e) NULL))
    if (up || !app$is_alive() || Sys.time() > deadline) {
      return(up)
    }
    Sys.sleep(0.1) # the polling interval while the app starts
  }
}

# What a background process has printed so far, kept: reading a callr process's output empties it, and an app's error
# output is needed both to find its address and to say why it stopped. `lines()` gives everything read, `read()` reads
# what is new first, `report()` is a few lines for a failure message.
app_output <- function(proc) {
  err <- character()
  out <- character()
  read <- function() {
    err <<- c(err, proc$read_error_lines())
    out <<- c(out, proc$read_output_lines())
    invisible(err)
  }
  tail_of <- function(lines) if (length(lines) == 0L) "(nothing)" else paste(utils::tail(lines, 20L), collapse = "\n")
  report <- function() {
    read()
    c(
      "i" = if (proc$is_alive()) "Its process is still running." else "Its process has ended.",
      "i" = paste0("Its error output (the last lines):\n", tail_of(err)),
      "i" = paste0("Its output (the last lines):\n", tail_of(out))
    )
  }
  list(read = read, lines = function() err, report = report)
}

# A free port for a server a test page loads. Chrome refuses some ports below 10081 for any page (1720, 5060, 6000 and
# others: net::ERR_UNSAFE_PORT), and httpuv::randomPort() can pick one (a macOS run picked 1720), so the port comes
# from above them.
browser_port <- function() httpuv::randomPort(min = 20000L, max = 49151L)

# Start a Shiny app made by `make()` (a function that gives the app, run in the background R) and wait until it answers.
# The app picks its own port and tries another when the one it picked was taken in the meantime (a port that is free
# when picked can be taken before the app binds it: test files run in parallel). The address is the one the app prints
# once it serves, so the server that answers there is this app's, never another test's. Shiny prints "Listening on" before
# it tries the port, so the app says "Serving on" itself, from a callback that runs only once Shiny serves requests. `ports` is for the helpers'
# own tests: ports to try first.
start_app <- function(make, env = parent.frame(), ..., ports = integer()) {
  environment(make) <- globalenv()
  path <- find.package("hovercraft")
  proc <- callr::r_bg(
    function(make, path, ports, ...) {
      if (dir.exists(file.path(path, "inst"))) {
        pkgload::load_all(path, quiet = TRUE)
      } else {
        library(hovercraft)
      }
      app <- make(...)
      for (attempt in 1:5) {
        # The range of browser_port(), written out: this runs in the app's own R, where the helpers are not loaded.
        port <- if (attempt <= length(ports)) ports[[attempt]] else httpuv::randomPort(min = 20000L, max = 49151L)
        serving <- later::later(function() message("Serving on http://127.0.0.1:", port), 0)
        taken <- tryCatch(
          {
            shiny::runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE)
            FALSE
          },
          error = function(e) {
            serving() # the port was taken: this attempt never served, so it says nothing
            if (grepl("Failed to create server", conditionMessage(e))) TRUE else stop(e)
          }
        )
        if (!taken) {
          return(invisible())
        }
        message("Port ", port, " was taken; trying another.")
      }
      stop("The app found no free port in 5 tries.")
    },
    args = list(make = make, path = path, ports = ports, ...),
    supervise = TRUE
  )
  withr::defer(proc$kill(), envir = env)
  output <- app_output(proc)
  url <- wait_listening(proc, output)
  if (is.null(url) || !wait_for_app(proc, url)) {
    # Say why: a page that never connects tells nothing about an app that did not start (#175).
    cli::cli_abort(c("The test app did not start{if (!is.null(url)) paste0(' answering at ', url)}.", output$report()))
  }
  list(url = url, proc = proc, report = output$report)
}

# The address a test app in `proc` prints once it serves ("Serving on http://127.0.0.1:1234", see start_app()), or NULL
# when the process ends or the shared limit passes first. Shiny's own "Listening on" comes before a taken port fails.
wait_listening <- function(proc, output) {
  deadline <- Sys.time() + browser_timeout / 1000
  repeat {
    heard <- utils::tail(grep("^Serving on http://127\\.0\\.0\\.1:[0-9]+", output$read(), value = TRUE), 1L)
    if (length(heard) == 1L) {
      return(sub("^Serving on ", "", heard))
    }
    if (!proc$is_alive() || Sys.time() > deadline) {
      return(NULL)
    }
    Sys.sleep(0.1) # the polling interval while the app starts
  }
}
