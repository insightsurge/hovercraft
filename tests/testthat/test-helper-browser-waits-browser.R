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
    expect_true(page$wait_until("document.getElementById('plain') !== null"))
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
    expect_error(page$click_id("plain", until = "false"), "clicked #plain: false did not hold within 1 s", fixed = TRUE)
    expect_length(page$press("a", until = "true"), 0L)
  })

  # #244: a script error, a page that never loads and a page that never goes quiet fail at once and say why.
  it("fails a script that throws with the page's own error, while a wait counts a throw as not yet", {
    expect_error(
      page$evaluate("document.querySelector('#missing').textContent"),
      "A script in the page threw an error"
    )
    expect_error(page$evaluate("document.querySelector('#missing').textContent"), "TypeError")
    withr::local_options(hovercraft.browser_wait = 1)
    expect_false(page$wait_until("document.querySelector('#missing').textContent === 'x'"))
  })

  it("fails a page that keeps changing, naming where it changed", {
    withr::local_options(hovercraft.browser_wait = 1)
    page$evaluate(
      "window.ticker = setInterval(() => { document.getElementById('plain').dataset.n = Date.now(); }, 20); 0"
    )
    withr::defer(page$evaluate("clearInterval(window.ticker); 0"))
    expect_error(page$settle(), "did not go quiet within 1 s: the page kept changing at button#plain", fixed = TRUE)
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

describe("the browser helpers' start-up", {
  it("brings a page's tab to the front before acting on it, when a second page hid it", {
    first <- local_page(page_file(place(tip_on(htmltools::tags$button("One", id = "one"), "First tip"), "left: 40px;")))
    second <- local_page(page_file(htmltools::tags$p("Second")))
    expect_identical(first$evaluate("document.visibilityState"), "hidden")
    expect_identical(first$hover("#one"), "First tip")
    expect_identical(first$evaluate("document.visibilityState"), "visible")
    expect_identical(second$evaluate("document.visibilityState"), "hidden")
  })

  it("fails a page that does not load, naming the address", {
    # A port nothing listens on: taken from the system, then freed.
    port <- httpuv::randomPort()
    expect_error(local_page(paste0("http://127.0.0.1:", port, "/")), "did not load", fixed = TRUE)
  })

  it("starts an app on another port when the one it tried first is taken, and reads its own address", {
    port <- httpuv::randomPort()
    held <- httpuv::startServer("127.0.0.1", port, list(call = function(req) list(status = 200L, body = "not the app")))
    withr::defer(held$stop())
    app <- start_app(
      function() shiny::shinyApp(shiny::tags$p(id = "own", "The app"), function(input, output) NULL),
      ports = port
    )
    expect_false(identical(app$url, paste0("http://127.0.0.1:", port)))
    page <- local_page(app$url)
    expect_true(page$wait_until("document.getElementById('own') !== null"))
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
