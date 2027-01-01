# A page in the shared Chrome. `local_page()` opens it and gives one list of functions, built in three layers, each on
# the ones before it:
#   page_reads()     what the page says now: `evaluate()`, `read()`, `text()`, `count()`, `rect()`, `shown()`, ...
#   page_waits()     until the page says so: `wait_until()` and the named waits, `settle()`, `hold()`
#   page_actions()   what a reader does: `hover()`, `press()`, `click_now()`, `focus()`, `pin()`, ...
# A function takes a CSS selector, in which `<attr:id>` stands for the engine's attribute name (`with_attrs()`).
# Something that more than one file needs goes in one of the layers, never into a test file.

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

# `x` as a JavaScript value, to write into a script: `js_value("it's")` is `"it's"` with its quotes.
js_value <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA))
}

# The JavaScript that finds the element a selector names.
js_find <- function(selector, all = FALSE) {
  sprintf("document.querySelector%s(%s)", if (all) "All" else "", js_value(with_attrs(selector)))
}

# The selectors of the tips on show: a hint, a pin, or either. `inside` narrows it to something in them:
# `hint_css(".hc-tip-handle")`.
hint_css <- function(inside = NULL) {
  paste(c(sprintf(".%1$s:not(.%1$s-pin):not([hidden])", engine_names()$css), inside), collapse = " ")
}
pin_css <- function(inside = NULL) {
  paste(c(sprintf(".%s-pin:not([hidden])", engine_names()$css), inside), collapse = " ")
}
tip_css <- function(inside = NULL) {
  paste(c(sprintf(".%s:not([hidden])", engine_names()$css), inside), collapse = " ")
}

# Opens a page (an HTML file or a URL) in a new tab of the shared Chrome. The tab is closed when the calling test ends,
# pass or fail. It returns once the page has loaded, and a Shiny page once it has connected (`connects = FALSE` for one
# that never does).
#   init       a script that runs before the page's own, to catch what happens while it loads
#   warnings   records the console's warnings too, for `page$warnings()`
#   real_time  the real clock: only for input whose timing Chrome sets itself, such as a tap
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
  # A close that fails (Chrome died meanwhile) must not hide the error that ended the test.
  withr::defer(
    tryCatch(if (session$parent$is_active()) session$close(), error = function(e) NULL),
    envir = env
  )
  console <- page_console(session, warnings)
  # Every page ends with a clean console: an error or a script that threw, which the test did not read itself with
  # `page$problems()`, fails the test that opened the page.
  withr::defer(
    if (length(console$unread())) {
      stop("The page logged errors: ", paste(console$unread(), collapse = " | "), call. = FALSE)
    },
    envir = env
  )
  # Leave the page first, so a page with a live connection (Shiny) is not cut off while its tab is closing.
  withr::defer(tryCatch(session$Page$navigate("about:blank", wait_ = TRUE), error = function(e) NULL), envir = env)

  # The tab's chromote session is there for input the page's functions do not cover (touch gestures, a raw move).
  page <- list(session = session, problems = console$problems, warnings = console$warnings)
  page <- c(page, page_reads(session))
  page <- c(page, page_waits(session, page))
  page <- c(page, page_actions(session, page))
  # Motion is on by default, whatever the machine says: the macOS and Windows CI runners ask for reduced motion, and
  # the engine honours it, so no tip would animate there. Tests of the reduced case set it with `emulate()`.
  page$emulate("prefers-reduced-motion", "no-preference")

  if (!is.null(init)) {
    session$Page$addScriptToEvaluateOnNewDocument(source = init)
  }
  address <- if (grepl("^https?://", html_file)) html_file else paste0("file://", normalizePath(html_file))
  went <- session$Page$navigate(address)
  # A page that cannot load (nothing listens at the address) must fail here, not as a missing element 30 s later.
  if (nzchar(went$errorText %||% "")) {
    cli::cli_abort("The page at {.url {address}} did not load: {went$errorText}.")
  }
  # Nothing is read from a page whose scripts are still loading, or that has not reached its server: no test says so.
  page$wait_until("document.readyState === 'complete'", counts = FALSE)
  if (connects && grepl("^https?://", address)) {
    page$wait_until("!window.Shiny || window.Shiny.shinyapp?.isConnected?.() === true", counts = FALSE)
  }
  page
}

# What the page writes on its console: `problems()` are the errors and the scripts that threw (a test that reads them
# has dealt with them, so `unread()` no longer has them), `warnings()` the warnings, when `keep_warnings` is TRUE.
page_console <- function(session, keep_warnings) {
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
    } else if (keep_warnings && identical(event$type, "warning")) {
      warned <<- c(warned, said)
    }
  })
  session$Runtime$exceptionThrown(callback = function(event) {
    problems <<- c(problems, event$exceptionDetails$text)
  })
  list(
    problems = function() {
      read <<- length(problems)
      problems
    },
    unread = function() utils::tail(problems, length(problems) - read),
    warnings = function() warned
  )
}

# What the page says now. A selector that matches nothing fails the test, with the page's own error, except in
# `count()`.
page_reads <- function(session) {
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
  # The same for an array or an object: a vector, a data frame or a list, as jsonlite simplifies it (`simplify`).
  read <- function(js, simplify = TRUE) {
    jsonlite::fromJSON(evaluate(sprintf("JSON.stringify((%s) ?? null)", js)), simplifyVector = simplify)
  }
  count <- function(selector) evaluate(paste0(js_find(selector, all = TRUE), ".length"))
  text <- function(selector) evaluate(paste0(js_find(selector), ".textContent"))
  attr <- function(selector, name) {
    evaluate(sprintf("%s.getAttribute(%s)", js_find(selector), js_value(with_attrs(name))))
  }
  # The same attribute of every element the selector matches, in page order.
  attrs <- function(selector, name) {
    as.character(read(sprintf(
      "[...%s].map((n) => n.getAttribute(%s))",
      js_find(selector, all = TRUE),
      js_value(with_attrs(name))
    )))
  }
  # Computed styles, by their names in JavaScript: one as a string, `style("#a", c(ink = "color", bg =
  # "backgroundColor"))` as a named list. `pseudo` is a pseudo-element, such as "::after".
  style <- function(selector, props, pseudo = "") {
    found <- read(sprintf(
      "((s) => %s.map((p) => s[p]))(getComputedStyle(%s, %s))",
      js_value(I(unname(props))),
      js_find(selector),
      js_value(pseudo)
    ))
    if (length(props) == 1L && is.null(names(props))) {
      found
    } else {
      as.list(stats::setNames(found, names(props) %||% props))
    }
  }
  # The element's box: a list of left, top, right, bottom, width and height in CSS pixels; `centre()` is its middle.
  rect <- function(selector) {
    read(sprintf(
      "((r) => ({ left: r.left, top: r.top, right: r.right, bottom: r.bottom, width: r.width, height: r.height }))(%s.getBoundingClientRect())",
      js_find(selector)
    ))
  }
  centre <- function(selector) {
    box <- rect(selector)
    c((box$left + box$right) / 2, (box$top + box$bottom) / 2)
  }
  # The words of every tip on show (hints and pins), in page order.
  shown <- function() read(shown_js())
  # The items that have a pin open, by their tip ids (or their own ids, without one), in order.
  pinned <- function() as.character(read(pinned_js()))
  # The app's `#seen` output holds a JSON object of what the server heard (`seen_inputs()`): one of its fields.
  reported <- function(name) {
    jsonlite::fromJSON(text("#seen"), simplifyVector = FALSE)[[name]]
  }
  list(
    evaluate = evaluate,
    read = read,
    count = count,
    text = text,
    attr = attr,
    attrs = attrs,
    style = style,
    rect = rect,
    centre = centre,
    shown = shown,
    pinned = pinned,
    reported = reported
  )
}

pinned_js <- function() {
  sprintf(
    "[...%s].map((n) => n.getAttribute(%s) ?? n.id).sort()",
    js_find("[<attr:open>=pin]", all = TRUE),
    js_value(engine_attribute("id"))
  )
}

shown_js <- function() {
  sprintf("[...%s].map((t) => t.textContent)", js_find(tip_css(), all = TRUE))
}

# Waits. Each one returns as soon as the page says so and fails the test, naming what it waited for, when the shared
# limit passes first: no test goes on as if a signal had come. A wait that got its signal counts as an expectation, so a
# wait stands on a line of its own, without `expect_true()` around it.
page_waits <- function(session, page) {
  # Waits until the JavaScript `js` is true in the page on two looks in a row; one that throws (an element that is not
  # drawn yet) is not yet true. With `fail = FALSE` it answers FALSE instead of failing. `counts = FALSE` is for the
  # helpers' own waits: they say nothing about the test.
  # The page looks by itself, every 10 ms: one question to Chrome a second instead of one for each look. An answer that
  # never comes (the page was left or reloaded meanwhile) counts as not yet.
  wait_until <- function(js, seconds = browser_wait(), fail = TRUE, counts = fail) {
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
        if (counts) {
          testthat::succeed()
        }
        return(invisible(TRUE))
      }
      if (waited() >= seconds) {
        if (fail) {
          cli::cli_abort("Waited {seconds} s and this never held in the page: {.code {js}}.")
        }
        return(invisible(FALSE))
      }
      if (is.null(held$result$value)) Sys.sleep(0.05) # the page is between two documents
    }
  }
  # The `until =` of an action: as `wait_until()`, naming the action too. A test that acts and then reads must wait for
  # the change it caused: `settle()` is not that signal, it only says nothing changed for a moment, and a change that
  # starts late (a Shiny round trip, the engine's timer) is not yet under way when it looks.
  wait_after <- function(action, until) {
    if (!wait_until(until, fail = FALSE)) {
      cli::cli_abort("{action}: {until} did not hold within {browser_wait()} s.")
    }
    invisible()
  }

  # An element is in the page, is gone, or is there `n` times (or more, with `at_least = TRUE`).
  wait_for <- function(selector, ...) wait_until(paste(js_find(selector), "!== null"), ...)
  wait_gone <- function(selector, ...) wait_until(paste(js_find(selector), "=== null"), ...)
  wait_count <- function(selector, n, at_least = FALSE) {
    sign <- if (at_least) ">=" else "==="
    wait_until(sprintf("%s.length %s %d", js_find(selector, all = TRUE), sign, as.integer(n)))
  }
  # The element's text has these words, `is` exactly these, or is `like` a regular expression.
  wait_text <- function(selector, has = NULL, is = NULL, like = NULL) {
    test <- if (!is.null(is)) {
      paste(" ===", js_value(as.character(is)))
    } else if (!is.null(like)) {
      sprintf(".match(new RegExp(%s)) !== null", js_value(like))
    } else {
      sprintf(".includes(%s)", js_value(has))
    }
    wait_until(sprintf("%s.textContent%s", js_find(selector), test))
  }
  # The element has this value in an attribute; NULL for no such attribute.
  wait_attr <- function(selector, name, value) {
    wait_until(sprintf("%s.getAttribute(%s) === %s", js_find(selector), js_value(with_attrs(name)), js_value(value)))
  }

  # A tip is on show (a hint or a pin), no hint is (a pin stays), a pin is, or none is.
  wait_open <- function() wait_for(tip_css())
  wait_closed <- function() wait_gone(hint_css())
  wait_pinned <- function() wait_for(pin_css())
  wait_unpinned <- function() wait_gone(pin_css())
  # The hint on show has its Pin button.
  wait_pin_button <- function() wait_for(hint_css(".hc-tip-handle"))
  # The tips on show have exactly these words, in page order: `wait_shown("Owls: 7 wins")`, or `wait_shown()` for none.
  wait_shown <- function(texts = character()) {
    wait_until(sprintf("JSON.stringify(%s) === JSON.stringify(%s)", shown_js(), js_value(I(as.character(texts)))))
  }
  # Exactly these items have a pin open, by their tip ids: `wait_pins()` for none.
  wait_pins <- function(ids = character()) {
    wait_until(sprintf("JSON.stringify(%s) === JSON.stringify(%s)", pinned_js(), js_value(I(sort(as.character(ids))))))
  }
  # Shiny has connected to its server.
  wait_connected <- function(fail = TRUE) {
    wait_until("window.Shiny?.shinyapp?.isConnected?.() === true", fail = fail)
  }
  # The JavaScript `test` is true of one field (as `v`) of what the app's `#seen` output says the server heard.
  wait_reported <- function(name, test) {
    wait_until(sprintf("((v) => !!(%s))(JSON.parse(%s.textContent)[%s])", test, js_find("#seen"), js_value(name)))
  }
  # The page has logged `n` more console warnings with these words than when it had logged `since` of them all
  # (`length(page$warnings())`); gives them. The warnings reach R while R talks to the page, so each look asks it for
  # something small. Needs `local_page(warnings = TRUE)`.
  wait_warned <- function(words, since = 0L, n = 1L) {
    found <- function() {
      page$evaluate("0")
      grep(words, utils::tail(page$warnings(), length(page$warnings()) - since), value = TRUE, fixed = TRUE)
    }
    if (!wait_polls(function() length(found()) >= n, browser_wait())) {
      cli::cli_abort("The page logged no warning with {.val {words}} within {browser_wait()} s.")
    }
    testthat::succeed()
    invisible(found())
  }

  # Lets this many of the page's seconds pass. Only for what a signal cannot tell: that nothing happens (a tip that must
  # stay shut, or stay open). Say in a comment what must not happen.
  hold <- function(seconds) {
    if (seconds > 0) {
      session$Runtime$evaluate(
        sprintf("new Promise((done) => setTimeout(done, %d))", as.integer(seconds * 1000)),
        awaitPromise = TRUE
      )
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
  list(
    wait_until = wait_until,
    wait_after = wait_after,
    wait_for = wait_for,
    wait_gone = wait_gone,
    wait_count = wait_count,
    wait_text = wait_text,
    wait_attr = wait_attr,
    wait_open = wait_open,
    wait_closed = wait_closed,
    wait_pinned = wait_pinned,
    wait_unpinned = wait_unpinned,
    wait_pin_button = wait_pin_button,
    wait_shown = wait_shown,
    wait_pins = wait_pins,
    wait_connected = wait_connected,
    wait_reported = wait_reported,
    wait_warned = wait_warned,
    hold = hold,
    settle = settle
  )
}

# What a reader does in the page.
page_actions <- function(session, page) {
  # The spot of the element the pointer goes to: a little in from its left edge, or its middle.
  spot <- function(selector, middle = FALSE) {
    if (!page$wait_for(selector, fail = FALSE)) {
      cli::cli_abort("No element matches {.val {selector}}.")
    }
    box <- page$rect(selector)
    c(if (middle) (box$left + box$right) / 2 else box$left + 10, (box$top + box$bottom) / 2)
  }
  # A condition: the element is where it was at the look before. With `on_it` its spot is also on the element itself,
  # not under something else or out of view, and it is scrolled to the middle of the window while it is not. What
  # matches `cover` may lie over the spot. An element the pointer passes through (a disabled button) leaves its parent
  # under the spot: still on it. One step in the page, so nothing moves between the looking and the answer.
  at_rest <- function(selector, on_it = FALSE, middle = FALSE, cover = NULL) {
    sprintf(
      paste0(
        "(() => { const n = %s; if (!n) return false; const r = n.getBoundingClientRect();",
        " const at = document.elementsFromPoint(r.x + %s, r.y + r.height / 2).find((e) => !e.closest(%s));",
        " const hit = !%s || (!!at && (n.contains(at) || at.contains(n)));",
        " if (!hit) n.scrollIntoView({ block: 'center', behavior: 'instant' });",
        " const box = [r.x, r.y, r.width, r.height].join(); const still = window.__aim === box; window.__aim = box;",
        " return hit && still; })()"
      ),
      js_find(selector),
      if (middle) "r.width / 2" else "10",
      js_value(cover %||% "no-cover"),
      js_value(on_it)
    )
  }
  # After an action: waits for the change it causes (`until`, a JavaScript condition), or lets `wait` of the page's
  # seconds pass where the test checks that nothing happens; then gives the words of the tips on show. `wait = 0` is for
  # a test that goes on to wait for a signal itself.
  then_shown <- function(action, wait, until) {
    if (is.null(until)) {
      page$hold(wait)
    } else {
      page$wait_after(action, until)
    }
    page$shown()
  }

  # Moves the pointer to a point in the page and, with `click = TRUE`, presses and releases a button there; `clicks = 2`
  # is a double click: the second press counts 2, and the page gets two clicks and a dblclick.
  mouse <- function(x, y, click = FALSE, clicks = 1L, button = "left") {
    session$Input$dispatchMouseEvent(type = "mouseMoved", x = x, y = y)
    for (count in seq_len(if (click) clicks else 0L)) {
      for (type in c("mousePressed", "mouseReleased")) {
        session$Input$dispatchMouseEvent(type = type, x = x, y = y, button = button, clickCount = count)
      }
    }
    invisible()
  }
  # Moves the pointer to the middle of the element, such as the hint on show, and waits for nothing.
  point_at <- function(selector) {
    at <- spot(selector, middle = TRUE)
    mouse(at[[1]], at[[2]])
  }
  # Moves the pointer onto the element, waits for the element's own hint to open and come to rest, then reads the tips
  # on show. A hint that never opens fails the test, naming the selector and what was under the pointer; the hint of the
  # tip the pointer left does not count. Pass `opens = FALSE` where no tip is expected to open (a tag with no tip, a
  # disabled tip, a check that nothing opens): the engine's open delay is held, and the tips on show are read.
  hover <- function(selector, opens = TRUE) {
    mouse(890, 690)
    # The engine's close delay, for the tip the pointer leaves: wait until no hint is on show, for the delay at most (a
    # hint that stays, such as one a focus holds open, gives no signal).
    page$wait_gone(hint_css(), seconds = 0.2, fail = FALSE)
    # A page still drawing (a table, a figure) moves the element under the pointer: aim once it has stopped.
    page$wait_until(at_rest(selector), fail = FALSE)
    aim <- function() {
      at <- spot(selector)
      mouse(at[[1]] - 2, at[[2]])
      mouse(at[[1]], at[[2]])
      at
    }
    at <- aim()
    if (!opens) {
      # No tip is expected: nothing to wait for, so hold for the engine's open delay (what a tip would take to open).
      page$hold(0.6)
      return(page$shown())
    }
    # The engine marks the tipped element, or the one that holds it (a table row), with its open kind: the hint on show
    # is this element's own when that mark says "hint" on it or an element around it. Read from the element the selector
    # names (the one under the pointer can be another, such as a table's scrolling layer), or from the one under the
    # pointer.
    own_js <- function(at) {
      sprintf(
        paste0(
          "(() => { const own = (n) => n?.closest('[%2$s]')?.getAttribute('%2$s') === 'hint';",
          " return (own(%1$s) || own(document.elementFromPoint(%3$f, %4$f))) && %5$s !== null; })()"
        ),
        js_find(selector),
        engine_attribute("open"),
        at[[1]],
        at[[2]],
        js_find(hint_css())
      )
    }
    # And it has stopped moving: a test that measures the tip after `hover()` reads where it rests. A tip with a join
    # line draws the line first and starts its own entrance only when the line's animation reports it has finished,
    # which happens on the next frame the page draws. Between the two nothing is running, and on a slow runner that gap
    # was read as rest. The engine marks the tip while its line draws, up to the moment its entrance starts: wait for
    # that mark to go too.
    still_js <- paste(
      "document.querySelector('[data-join-drawing]') === null &&",
      "document.getAnimations().every((a) =>",
      "a.playState !== 'running' || a.effect.getComputedTiming().iterations === Infinity)"
    )
    seconds <- browser_wait()
    until <- Sys.time() + seconds
    repeat {
      opened <- page$wait_until(sprintf("(%s) && (%s)", own_js(at), still_js), 1, fail = FALSE)
      if (opened || Sys.time() > until) {
        break
      }
      # The page moved the element away from the pointer (never a tip that is late): point at it again, as a reader does.
      if (!identical(spot(selector), at)) {
        at <- aim()
      }
    }
    if (!opened) {
      why <- if (isTRUE(page$evaluate(own_js(at)))) "its hint was still moving" else "no hint of its own showed"
      # Where the pointer was and what was under it: a page that moved after the box was read shows here.
      under <- page$evaluate(sprintf(
        paste0(
          "(() => { const at = document.elementFromPoint(%1$f, %2$f); const r = %3$s?.getBoundingClientRect();",
          " const name = (e) => e ? e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') : 'nothing';",
          " return 'the pointer at ' + Math.round(%1$f) + ', ' + Math.round(%2$f) + ' was over ' + name(at) +",
          " (r ? '; the element is now at ' + Math.round(r.left) + ', ' + Math.round(r.top) : '; the element is gone'); })()"
        ),
        at[[1]],
        at[[2]],
        js_find(selector)
      ))
      cli::cli_abort("hovered {selector}: no tip opened within {seconds} s ({why}; {under}).")
    }
    page$shown()
  }
  # The same for an element that may be out of view: scrolls it to the middle of the window, and hovers once its spot is
  # on the element itself (#244: a row on a page of seventeen tables moved 130 px down under the pointer). A tip on show
  # (the hint of the last hover, a pin) may cover the spot.
  hover_in_view <- function(selector, opens = TRUE) {
    cover <- sprintf(".%s, [class*=\"hc-\"][class*=\"-strip\"]", engine_names()$css)
    if (page$wait_for(selector, fail = FALSE)) {
      scroll_to(selector)
    }
    if (!page$wait_until(at_rest(selector, on_it = TRUE, cover = cover), fail = FALSE)) {
      cli::cli_abort("{selector} did not come to rest in view within {browser_wait()} s.")
    }
    page$settle(0.1)
    hover(selector, opens = opens)
  }
  # Hovers the element (`opens` as for `hover()`), then clicks it with the mouse. `wait` and `until`: see `then_shown()`.
  click <- function(selector, wait = 0.7, until = NULL, opens = TRUE) {
    hover(selector, opens = opens)
    at <- spot(selector)
    mouse(at[[1]], at[[2]], click = TRUE)
    then_shown(sprintf("clicked %s", selector), wait, until)
  }
  # A real press and release of the mouse at the middle of the element, for what answers a pointer and not a click (a
  # selectize list, a slider, a cell that opens an editor). It waits until the middle is on the element itself and at
  # rest, so a list that is still opening or a table that redraws does not take the press (#244, #454).
  click_at <- function(selector, until = NULL, clicks = 1L, button = "left") {
    if (!page$wait_until(at_rest(selector, on_it = TRUE, middle = TRUE), fail = FALSE)) {
      cli::cli_abort("The middle of {selector} did not come to rest in view within {browser_wait()} s.")
    }
    at <- spot(selector, middle = TRUE)
    mouse(at[[1]], at[[2]], click = TRUE, clicks = clicks, button = button)
    if (!is.null(until)) {
      page$wait_after(sprintf("clicked at %s", selector), until)
    }
    invisible()
  }
  # Clicks the element, found and clicked in one step in the page, as a person's click is. Use it for anything Shiny can
  # redraw: a click by pointer position takes two steps (read the box, then press there), and a redraw between them
  # lands the press on whatever moved in. `until` is a JavaScript condition to wait for after the click.
  click_now <- function(selector, until = NULL) {
    if (page$count(selector) == 0L) {
      cli::cli_abort("No element matches {.val {selector}}.")
    }
    page$evaluate(sprintf("%s.click()", js_find(selector)))
    if (!is.null(until)) {
      page$wait_after(sprintf("clicked %s", selector), until)
    }
    invisible()
  }

  # Presses the More (or Less) button on show with the mouse, and waits until the tip it changes is at rest.
  press_more <- function(until = NULL) {
    click_at(".hc-more-strip:not([hidden]) .hc-more-strip-button", until)
    page$settle()
  }

  # Presses and releases a key the way a keyboard does (focus-visible follows), with Ctrl or Shift held when `ctrl` or
  # `shift` is TRUE. `wait` and `until`: see `then_shown()`.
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
    code <- if (key == " ") {
      "Space"
    } else if (nchar(key) == 1L) {
      paste0("Key", toupper(key))
    } else {
      key
    }
    args <- list(
      key = key,
      code = code,
      windowsVirtualKeyCode = if (key %in% names(codes)) unname(codes[[key]]) else utf8ToInt(toupper(key)),
      modifiers = (if (ctrl) 2L else 0L) + (if (shift) 8L else 0L)
    )
    do.call(session$Input$dispatchKeyEvent, c(list(type = "rawKeyDown"), args))
    do.call(session$Input$dispatchKeyEvent, c(list(type = "keyUp"), args))
    then_shown(sprintf("pressed %s", key), wait, until)
  }
  # Types text into the focused field, as a keyboard's text does: the page gets its input events. It waits until the
  # field holds the text; what the page does with it (a search, a filtered list) is for the test to wait for.
  type <- function(text) {
    session$Input$insertText(text = text)
    page$wait_after(
      sprintf("typed %s", text),
      sprintf("(document.activeElement?.value ?? '').includes(%s)", js_value(text))
    )
  }
  focus <- function(selector) {
    page$evaluate(sprintf("%s.focus()", js_find(selector)))
    invisible()
  }
  # Takes the focus off whatever has it.
  blur <- function() {
    page$evaluate("document.activeElement?.blur()")
    invisible()
  }
  # Focuses the element and presses the pin key. A table's keyboard layer gives a row its tab stop a frame after drawing
  # it, so the focus is tried until the element holds it (a button or a link takes it at once); the test fails, naming
  # the selector, when it never does. Where the test goes on to wait for the pin.
  pin_key <- function(selector) {
    page$wait_after(
      sprintf("focused %s for the pin key", selector),
      sprintf("((n) => { n?.focus(); return !!n && document.activeElement === n; })(%s)", js_find(selector))
    )
    press("p", wait = 0)
  }
  # Pins the element's tip from a script, as the reader's key would, so nothing depends on where a pointer lands. Gives
  # the engine's answer: whether it pinned.
  pin <- function(selector) {
    page$evaluate(sprintf(
      "window.%s.pin(%s, { by: 'reader', via: 'key' })",
      engine_names()$global,
      js_find(selector)
    ))
  }
  # Closes every tip from a script, and waits until no pin is on show and no table row has one's panel under it.
  close_all <- function() {
    page$evaluate(sprintf("window.%s.close(); 0", engine_names()$global))
    page$wait_gone(paste0(pin_css(), ", [data-hc-panel]"), counts = FALSE)
    invisible()
  }
  # Scrolls the element to the middle of the window and waits until the page is quiet (`settle = FALSE` for one whose
  # server has gone: Shiny then says it is busy for good).
  scroll_to <- function(selector, settle = TRUE) {
    page$evaluate(sprintf("%s.scrollIntoView({ block: 'center', behavior: 'instant' })", js_find(selector)))
    if (settle) {
      page$settle()
    }
    invisible()
  }
  # Takes the focus and the pointer off every item, and lets the hint they held open go: the next step starts at the top
  # of a page where nothing is about to open or close. `reset()` closes the pins first.
  let_go <- function() {
    page$evaluate("document.activeElement?.blur(); window.scrollTo({ top: 0, left: 0, behavior: 'instant' })")
    mouse(5, 5)
    page$wait_until(paste(js_find(hint_css()), "=== null"), counts = FALSE)
    # The engine's own open and close delays, for the item the pointer just left: no signal says they have run out.
    page$hold(0.4)
  }
  reset <- function() {
    close_all()
    let_go()
  }

  # A finger tap at a point, with touch emulation on until `touch_off()`: the page gets touch pointer events, then the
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
  # Emulates a media feature of the reader, such as `emulate("prefers-reduced-motion", "reduce")`. Chrome replaces the
  # whole list on every call, so every feature set so far is sent, not only the new one.
  media <- list()
  emulate <- function(feature, value) {
    media[[feature]] <<- value
    features <- lapply(names(media), function(name) list(name = name, value = media[[name]]))
    session$Emulation$setEmulatedMedia(features = features)
    invisible()
  }
  # Gives the page this size in CSS pixels, such as `viewport(375, 700)` for a phone; `viewport(900, 700)` puts it back.
  # It returns when the page has that size; `resize()` also waits until the page is quiet. Neither says that the page
  # has reacted (a tip placed again): that is for the test to wait for.
  viewport <- function(width, height) {
    session$Emulation$setDeviceMetricsOverride(width = width, height = height, deviceScaleFactor = 1, mobile = FALSE)
    page$wait_after(
      sprintf("resized to %s x %s", width, height),
      sprintf("window.innerWidth === %d && window.innerHeight === %d", as.integer(width), as.integer(height))
    )
  }
  resize <- function(width, height) {
    viewport(width, height)
    page$settle()
    invisible()
  }
  list(
    mouse = mouse,
    point_at = point_at,
    hover = hover,
    hover_in_view = hover_in_view,
    click = click,
    click_at = click_at,
    click_now = click_now,
    press_more = press_more,
    press = press,
    type = type,
    focus = focus,
    blur = blur,
    pin_key = pin_key,
    pin = pin,
    close_all = close_all,
    scroll_to = scroll_to,
    let_go = let_go,
    reset = reset,
    touch_tap = touch_tap,
    touch_off = touch_off,
    emulate = emulate,
    viewport = viewport,
    resize = resize
  )
}
