skip_if_no_browser()

# The failure paths of the browser helpers (#175): a wait that never gets its signal fails the test and says which wait
# it was, and `hover()` does not take the hint of the tip the pointer has left for its own. The limit is shortened here
# so that a wait that must fail fails in a second.
describe("the browser helpers' waits", {
  page <- local_page(page_file(
    place(tip_on(htmltools::tags$button("Tipped", id = "tipped"), "A tip"), "left: 40px; top: 40px;"),
    place(htmltools::tags$button("Plain", id = "plain"), "left: 40px; top: 200px;")
  ))

  it("starts", {
    page$wait_for("#plain")
  })

  it("fails a hover on a tag with no tip, naming the selector, unless no tip is expected", {
    withr::local_options(hovercraft.browser_wait = 1)
    expect_error(
      page$hover("#plain"),
      "hovered #plain: no tip opened within 1 s (no hint of its own showed; the pointer at",
      fixed = TRUE
    )
    # It says what was under the pointer, so a page that moved after the box was read shows in the message (#244).
    expect_error(page$hover("#plain"), "was over button#plain; the element is now at 40, 200", fixed = TRUE)
    expect_length(page$hover("#plain", opens = FALSE), 0L)
  })

  it("does not take the hint of the tip the pointer has left for the hint of the tag it is on now", {
    withr::local_options(hovercraft.browser_wait = 1)
    expect_identical(page$hover("#tipped"), "A tip")
    expect_error(page$hover("#plain"), "hovered #plain: no tip opened", fixed = TRUE)
  })

  it("fails an action whose change never comes, naming the action and the expression", {
    withr::local_options(hovercraft.browser_wait = 1)
    expect_error(page$press("a", until = "false"), "pressed a: false did not hold within 1 s", fixed = TRUE)
    expect_error(
      page$click_now("#plain", until = "false"),
      "clicked #plain: false did not hold within 1 s",
      fixed = TRUE
    )
    expect_length(page$press("a", until = "true"), 0L)
  })

  # #244: a script error, a page that never loads and a page that never goes quiet fail at once and say why.
  it("fails a script that throws with the page's own error, while a wait counts a throw as not yet", {
    expect_error(
      page$text("#missing"),
      "A script in the page threw an error"
    )
    expect_error(page$text("#missing"), "TypeError")
    withr::local_options(hovercraft.browser_wait = 1)
    expect_error(page$wait_text("#missing", is = "x"), "never held", fixed = TRUE)
  })

  it("fails a page that keeps changing, naming where it changed", {
    withr::local_options(hovercraft.browser_wait = 1)
    page$evaluate(
      "window.ticker = setInterval(() => { document.getElementById('plain').dataset.n = Date.now(); }, 20); 0"
    )
    withr::defer(page$evaluate("clearInterval(window.ticker); 0"))
    # The limit is a second of the wall's clock, not of the page's faster one.
    took <- system.time(
      expect_error(page$settle(), "did not go quiet within 1 s: the page kept changing at button#plain", fixed = TRUE)
    )
    expect_gte(took[["elapsed"]], 1)
  })

  it("keeps every emulated feature when one more is set", {
    reduced <- "matchMedia('(prefers-reduced-motion: reduce)').matches"
    dark <- "matchMedia('(prefers-color-scheme: dark)').matches"
    page$emulate("prefers-reduced-motion", "reduce")
    page$emulate("prefers-color-scheme", "dark")
    expect_true(page$evaluate(reduced))
    expect_true(page$evaluate(dark))
    page$emulate("prefers-reduced-motion", "no-preference")
    expect_false(page$evaluate(reduced))
    expect_true(page$evaluate(dark))
    page$emulate("prefers-color-scheme", "light")
  })
})

# A tip with a join line draws the line first and starts its own entrance when the line's animation reports it has
# finished, on the next frame the page draws. On a slow runner that frame came late, nothing ran in between, and
# `hover()` read the tip before its entrance started (#479). Here the line's report is held back on purpose, as a late
# frame holds it back, so the gap is there on every run.
describe("the browser helpers' waits on a tip that draws its join line", {
  page <- local_page(page_file(
    use_hovercraft(style = tip_style("modern", join = "leader")),
    place(tip_on(htmltools::tags$button("Joined", id = "joined"), "A joined tip"), "left: 300px; top: 200px;")
  ))

  it("waits in hover() until the tip's own entrance has started", {
    page$evaluate(paste(
      "window.__frames = []; const start = Element.prototype.animate;",
      "Element.prototype.animate = function (keyframes, options) {",
      "window.__frames.push(JSON.stringify(keyframes)); return start.call(this, keyframes, options); };",
      "const finished = Object.getOwnPropertyDescriptor(Animation.prototype, 'finished');",
      "Object.defineProperty(Animation.prototype, 'finished', { get() {",
      "return finished.get.call(this).then((v) => new Promise((r) => setTimeout(() => r(v), 150))); } }); 0"
    ))
    expect_identical(page$hover("#joined"), "A joined tip")
    frames <- unlist(page$read("window.__frames"))
    # The line drew, and the tip's entrance had started when hover() came back.
    expect_match(frames, "strokeDashoffset", all = FALSE)
    expect_match(frames, '^\\[\\{"opacity":0', all = FALSE)
  })

  it("counts a join line still drawing as busy in settle()", {
    withr::local_options(hovercraft.browser_wait = 1)
    page$evaluate("document.getElementById('joined').dataset.joinDrawing = 'true'; 0")
    withr::defer(page$evaluate("delete document.getElementById('joined').dataset.joinDrawing; 0"))
    expect_error(page$settle(), "did not go quiet within 1 s: a tip was drawing its join line", fixed = TRUE)
  })
})

describe("the browser helpers' start-up", {
  # Once the display is off, a tab behind another one no longer becomes hidden in a Chrome that is open (#527).
  it("keeps a Mac's display on while the tests run", {
    skip_if_not(identical(Sys.info()[["sysname"]], "Darwin"), "Only a Mac's display matters")
    test_browser()
    held <- system2("pgrep", c("-f", shQuote(sprintf("caffeinate -d -w %d$", Sys.getpid()))), stdout = TRUE)
    expect_length(held, 1L)
  })

  it("fails a page that does not load, naming the address", {
    # A port nothing listens on: taken from the system, then freed.
    port <- browser_port()
    expect_error(local_page(paste0("http://127.0.0.1:", port, "/")), "did not load", fixed = TRUE)
  })

  it("starts an app on another port when the one it tried first is taken, and reads its own address", {
    port <- browser_port()
    held <- httpuv::startServer("127.0.0.1", port, list(call = function(req) list(status = 200L, body = "not the app")))
    withr::defer(held$stop())
    app <- start_app(
      function() shiny::shinyApp(shiny::tags$p(id = "own", "The app"), function(input, output) NULL),
      ports = port
    )
    expect_false(identical(app$url, paste0("http://127.0.0.1:", port)))
    page <- local_page(app$url)
    page$wait_for("#own")
    expect_match(paste(app$report(), collapse = "\n"), paste("Port", port, "was taken"), fixed = TRUE)
  })

  it("takes no address from a Listening line alone: Shiny prints it before it tries the port", {
    # The moment between Shiny's "Listening on" and its failure on a taken port: the app is not serving there.
    output <- list(read = function() c("", "Listening on http://127.0.0.1:29407"))
    proc <- list(is_alive = function() FALSE)
    expect_null(wait_listening(proc, output))
    output <- list(read = function() c("Listening on http://127.0.0.1:1", "Serving on http://127.0.0.1:16773"))
    expect_identical(wait_listening(proc, output), "http://127.0.0.1:16773")
  })

  it("fails a bench page that never connects, with the bench's own output", {
    withr::local_options(hovercraft.browser_wait = 1)
    # A page with no Shiny on it, given as the bench's address: it loads but never connects.
    file <- page_file(htmltools::tags$p("No Shiny here"))
    bench <- list(url = file, report = function() c("i" = "The bench said: nothing."))
    expect_error(bench_page(bench), "did not connect to Shiny")
    expect_error(bench_page(bench), "The bench said: nothing.", fixed = TRUE)
  })
})

# Every browser test rests on these: a reader that gives the wrong thing, or a wait that says yes too early, would make
# tests pass that should not.
describe("the page's readers and named waits", {
  page <- local_page(
    page_file(
      use_hovercraft(),
      place(
        tip_on(htmltools::tags$button("Tipped", id = "tipped"), "A tip", id = "t1", pin = TRUE),
        "left: 40px; top: 40px;"
      ),
      place(htmltools::tags$button("Plain", id = "plain", class = "b", `data-n` = "1"), "left: 40px; top: 200px;"),
      place(htmltools::tags$button("Other", id = "other", class = "b", `data-n` = "2"), "left: 40px; top: 260px;"),
      place(htmltools::tags$div(id = "cover", style = "width: 200px; height: 40px"), "left: 40px; top: 255px;")
    ),
    warnings = TRUE
  )

  it("read the text, attributes, styles and box of an element, and every match of a selector", {
    expect_identical(page$text("#plain"), "Plain")
    expect_identical(page$attr("#plain", "data-n"), "1")
    expect_null(page$attr("#plain", "data-none"))
    expect_identical(page$attrs(".b", "data-n"), c("1", "2"))
    expect_identical(page$count(".b"), 2L)
    expect_identical(page$style("#cover", "height"), "40px")
    expect_identical(page$style("#cover", c(wide = "width", high = "height")), list(wide = "200px", high = "40px"))
    expect_equal(page$rect("#cover")[c("left", "top", "width")], list(left = 40, top = 255, width = 200))
    expect_equal(page$centre("#cover"), c(140, 275))
    expect_error(page$text("#missing"), "TypeError")
  })

  it("tell the hint, the pin and any tip on show apart", {
    page$hover("#tipped")
    expect_identical(c(page$count("<tip>"), page$count("<hint>"), page$count("<pin>")), c(1L, 1L, 0L))
    expect_identical(page$pinned(), character())
    page$pin(item_css("t1"))
    page$wait_pins("t1")
    expect_identical(page$count("<pin>"), 1L)
    page$reset()
    expect_identical(page$count("<tip>"), 0L)
    expect_identical(page$pinned(), character())
  })

  it("fail when what they wait for does not come", {
    withr::local_options(hovercraft.browser_wait = 0.3)
    never <- list(
      function() page$wait_for("#missing"),
      function() page$wait_gone("#plain"),
      function() page$wait_count(".b", 1),
      function() page$wait_count(".b", 3, at_least = TRUE),
      function() page$wait_text("#plain", "Plane"),
      function() page$wait_text("#plain", is = "Plai"),
      function() page$wait_text("#plain", like = "^lain"),
      function() page$wait_text("#missing", "Plain"),
      function() page$wait_attr("#plain", "data-n", "2"),
      function() page$wait_attr("#plain", "data-n", NULL),
      function() page$wait_open(),
      function() page$wait_pinned(),
      function() page$wait_pin_button(),
      function() page$wait_shown("A tip"),
      function() page$wait_pins("t1")
    )
    for (wait in never) {
      expect_error(wait(), "this never held in the page", fixed = TRUE)
    }
    expect_error(page$wait_warned("no such words"), "logged no warning with", fixed = TRUE)
  })

  it("count as an expectation where the test waits, and not where a helper does", {
    counted <- function(code) {
      n <- 0L
      withCallingHandlers(code, expectation_success = function(cond) n <<- n + 1L)
      n
    }
    expect_identical(counted(page$wait_text("#plain", like = "^Pl")), 1L)
    expect_identical(counted(page$wait_for("#missing", seconds = 0.1, fail = FALSE)), 0L)
    expect_identical(counted(page$hover("#tipped")), 0L)
    expect_identical(counted(page$reset()), 0L)
  })

  it("press the mouse only once the middle of the element is free", {
    withr::local_options(hovercraft.browser_wait = 0.5)
    expect_error(page$click_at("#other"), "The middle of #other did not come to rest in view", fixed = TRUE)
    page$evaluate("document.getElementById('cover').remove(); 0")
    page$evaluate("document.getElementById('other').addEventListener('mousedown', () => { window.pressed = true; }); 0")
    page$click_at("#other", until = "window.pressed === true")
  })
})

# The helpers that act on a field or on the console.
describe("the browser helpers' keys, typing, console and log", {
  page <- local_page(
    page_file(
      place(htmltools::tags$button("Plain", id = "plain"), "left: 40px; top: 40px;"),
      place(htmltools::tags$div("Not a tab stop", id = "inert"), "left: 40px; top: 120px;"),
      place(htmltools::tags$input(id = "field", type = "text"), "left: 40px; top: 200px;"),
      place(
        htmltools::tags$input(id = "locked", type = "text", onbeforeinput = "event.preventDefault()"),
        "left: 40px; top: 280px;"
      ),
      htmltools::tags$script("console.warn('a warning'); console.error('an error');")
    ),
    warnings = TRUE
  )

  it("records the console's warnings only for a page that asks, and the errors either way", {
    page$wait_for("#field")
    expect_identical(page$warnings(), "a warning")
    expect_identical(page$problems(), "an error")
    quiet <- local_page(page_file(htmltools::tags$script("console.warn('a warning');")))
    quiet$wait_until("document.readyState === 'complete'")
    expect_identical(quiet$warnings(), character())
  })

  it("focuses the element for the pin key at once on a plain button, which has no tabindex attribute", {
    expect_false(page$evaluate("document.getElementById('plain').hasAttribute('tabindex')"))
    took <- system.time(page$pin_key("#plain"))[["elapsed"]]
    expect_identical(page$evaluate("document.activeElement.id"), "plain")
    expect_lt(took, 10)
  })

  it("fails the pin key on an element that cannot take the focus, naming the selector", {
    withr::local_options(hovercraft.browser_wait = 1)
    expect_error(page$pin_key("#inert"), "focused #inert for the pin key", fixed = TRUE)
    expect_error(page$pin_key("#missing"), "focused #missing for the pin key", fixed = TRUE)
  })

  it("types text into the focused field and waits until the field holds it", {
    page$focus("#field")
    page$type("ab")
    page$type("c")
    page$wait_until("document.getElementById('field').value === 'abc'")
  })

  it("fails typing when the field does not take the text, naming the text", {
    withr::local_options(hovercraft.browser_wait = 1)
    page$focus("#locked")
    expect_error(page$type("x"), "typed x", fixed = TRUE)
  })
})
