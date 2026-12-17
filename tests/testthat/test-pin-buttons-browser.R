skip_if_no_browser()

# The buttons in a tip's corner: the engine's pin handle in a hint, and More where `tip_more(where = "top")` puts it,
# beside the handle in a hint and beside Close in a pinned tip.
describe("the buttons in a tip's corner", {
  item <- function(id, label, ..., top, left, more = NULL, pin = TRUE, style = NULL, labels = NULL) {
    place(
      tip_on(
        htmltools::tags$div(label, id = id, tabindex = "0", ...),
        paste(label, "says something short."),
        id = paste0(id, "_tip"),
        pin = pin,
        more = more,
        style = style,
        labels = labels
      ),
      sprintf("top: %dpx; left: %dpx;", top, left)
    )
  }
  file <- page_file(
    htmltools::tags$style(".hovercraft-more-strip-button { --hovercraft-more-bg: rgb(0, 128, 0); }"),
    item("a", "Plain pin", top = 60L, left = 40L),
    item("b", "No pin", top = 60L, left = 500L, pin = FALSE),
    item("c", "Disabled", `aria-disabled` = "true", top = 160L, left = 40L),
    item("d", "More below", top = 160L, left = 500L, more = "Long words for the bottom."),
    item("e", "More above", top = 300L, left = 40L, more = tip_more("Long words for the top.", where = "top")),
    item(
      "f",
      "Themed",
      top = 300L,
      left = 500L,
      style = tip_style(theme = tip_theme(buttons = tip_rect(colour = c("#b91c1c", dark = "#fca5a5"))))
    ),
    item("g", "Own word", top = 440L, left = 40L, labels = c(pin = "Keep")),
    item(
      "h",
      "Themed More",
      top = 440L,
      left = 500L,
      more = tip_more("Long words.", where = "top"),
      style = tip_style(theme = tip_theme(more = tip_rect(colour = c("#1d4ed8", dark = "#93c5fd"))))
    ),
    item(
      "i",
      "Typed",
      top = 560L,
      left = 40L,
      more = tip_more(htmltools::HTML('<input id="typed" type="text" aria-label="Note">'))
    )
  )
  page <- local_page(file, environment())
  css <- tip_names()$css
  hint <- sprintf(".%s:not(.%s-pin):not([hidden])", css, css)
  pin <- sprintf(".%s.%s-pin:not([hidden])", css, css)
  handle <- sprintf("%s .%s-handle", hint, css)
  slot_more <- ".hovercraft-more-slot"
  rest <- function() {
    # Through the engine's door: Escape in a field of a pinned tip is the field's first.
    page$evaluate(sprintf("window.%s?.close(); 0", tip_names()$global))
    # Closing a pinned tip returns the focus to its item, so it is taken off after the pin has gone.
    expect_true(page$wait_unpinned())
    page$evaluate("document.activeElement?.blur()")
    page$mouse(890, 5, FALSE)
    expect_true(page$wait_until(sprintf("document.querySelector('%s, %s') === null", hint, pin)))
    # The engine's own open and close delays for the tip the pointer just left: no signal says they have run out.
    page$hold(0.4)
  }
  count <- function(selector) page$evaluate(sprintf("document.querySelectorAll('%s').length", selector))
  attribute <- function(selector, name) {
    page$evaluate(sprintf("document.querySelector('%s')?.getAttribute('%s')", selector, name))
  }
  # The class names of the slot's buttons, in order.
  slot_of <- function(box) {
    page$evaluate(sprintf(
      "[...document.querySelectorAll('%s .%s-buttons > *')].map((b) => [...b.classList].find((c) => c !== '%s-button') ?? '').join(' ')",
      box,
      css,
      css
    ))
  }
  click <- function(selector, until) {
    at <- page$centre(selector)
    page$mouse(at[[1]], at[[2]], click = TRUE)
    expect_true(page$wait_until(until))
  }

  it("draws the handle in the hint of an item that can pin, which pins it without a click on the item", {
    rest()
    page$hover("#a")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", handle)))
    expect_identical(attribute(handle, "aria-label"), "Pin")
    expect_identical(attribute(handle, "tabindex"), "-1")
    expect_identical(count(".hovercraft-pin-strip"), 0L)
    click(handle, sprintf("document.querySelector('%s') !== null", pin))
    expect_identical(slot_of(pin), sprintf("%s-close", css))
  })

  it("draws no handle on an item with no pin, or on a disabled one", {
    for (id in c("#b", "#c")) {
      rest()
      page$hover(id)
      expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
      expect_identical(count(handle), 0L, info = id)
    }
  })

  it("still pins with the P key", {
    rest()
    page$evaluate("document.getElementById('a').focus()")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
  })

  it("keeps More at the bottom by default, in the hint and the pin, and out of the corner", {
    rest()
    page$hover("#d")
    expect_true(page$wait_until("document.querySelector('.hovercraft-more-strip-hint:not([hidden])') !== null"))
    expect_identical(count(slot_more), 0L)
    expect_identical(slot_of(hint), sprintf("%s-handle", css))
    click(handle, sprintf("document.querySelector('%s') !== null", pin))
    expect_true(page$wait_until("document.querySelector('.hovercraft-more-strip:not([hidden])') !== null"))
    expect_identical(slot_of(pin), sprintf("%s-close", css))
  })

  it("puts More in the corner with where = \"top\", the same count in the hint and the pin", {
    rest()
    page$hover("#e")
    expect_true(page$wait_until(sprintf("document.querySelector('%s %s') !== null", hint, slot_more)))
    expect_identical(slot_of(hint), sprintf("hovercraft-more-slot %s-handle", css))
    expect_identical(attribute(paste(hint, slot_more), "aria-label"), "More")
    expect_identical(attribute(paste(hint, slot_more), "aria-expanded"), "false")
    expect_identical(page$evaluate("document.querySelector('.hovercraft-more-strip:not([hidden])') === null"), TRUE)
    expect_identical(attribute(hint, "data-buttons"), "corner")
    long <- "Long words for the top."
    shows <- function(box, has = "true") {
      sprintf("document.querySelector('%s')?.textContent.includes('%s') === %s", box, long, has)
    }
    click(paste(hint, slot_more), shows(hint))
    expect_identical(attribute(paste(hint, slot_more), "aria-label"), "Less")
    expect_identical(attribute(paste(hint, slot_more), "aria-expanded"), "true")
    click(handle, shows(pin))
    expect_identical(slot_of(pin), sprintf("hovercraft-more-slot %s-close", css))
    expect_identical(count(".hovercraft-more-strip:not([hidden])"), 0L)
    click(paste(pin, slot_more), shows(pin, "false"))
    expect_identical(attribute(paste(pin, slot_more), "aria-label"), "More")
  })

  it("keeps the keyboard focus on More in a pinned tip when the tip is drawn again", {
    rest()
    page$evaluate("document.getElementById('e').focus()")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    page$evaluate(sprintf("document.querySelector('%s %s').focus()", pin, slot_more))
    # The M key, not Enter: the helper's key press gives a button no click of its own.
    page$press("m", wait = 0)
    expect_true(page$wait_until(sprintf(
      "document.activeElement?.classList.contains('hovercraft-more-slot') && document.activeElement.getAttribute('aria-expanded') === 'true'"
    )))
    # One Escape closes the tip from there: an open More is not a list that takes the key.
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("colours the handle by the theme's buttons block", {
    rest()
    page$hover("#f")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", handle)))
    expect_identical(
      page$evaluate(sprintf("getComputedStyle(document.querySelector('%s')).color", handle)),
      "rgb(185, 28, 28)"
    )
  })

  it("names the handle by a tag's own pin label", {
    rest()
    page$hover("#g")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", handle)))
    expect_identical(attribute(handle, "aria-label"), "Keep")
  })

  it("colours the top More by the theme's more block", {
    rest()
    page$hover("#h")
    expect_true(page$wait_until(sprintf("document.querySelector('%s %s') !== null", hint, slot_more)))
    expect_identical(
      page$evaluate(sprintf("getComputedStyle(document.querySelector('%s %s')).color", hint, slot_more)),
      "rgb(29, 78, 216)"
    )
  })

  it("reaches the top More with Tab in a pinned tip", {
    rest()
    page$evaluate("document.getElementById('e').focus()")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    on_more <- "document.activeElement?.classList.contains('hovercraft-more-slot')"
    # The pin's own order: at most one press for each of its stops.
    for (i in 1:4) {
      if (isTRUE(page$evaluate(on_more))) {
        break
      }
      page$press("Tab", wait = 0)
      page$settle()
    }
    expect_true(page$wait_until(on_more))
  })

  # Where the first block sits inside its box, and the box's height: the same in a hint and in its pinned tip.
  shape <- function(box) {
    page$settle()
    jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const box = document.querySelector('%s'); const b = box.getBoundingClientRect(); const t = box.querySelector('.%s-text').getBoundingClientRect(); return JSON.stringify([t.left - b.left, t.top - b.top, b.height]); })()",
      box,
      css
    )))
  }
  for (dir in c("ltr", "rtl")) {
    for (id in c("a", "e")) {
      it(paste("keeps the words and the height as the hint is pinned:", id, dir), {
        rest()
        page$evaluate(sprintf("document.documentElement.dir = '%s'", dir))
        withr::defer(page$evaluate("document.documentElement.dir = 'ltr'; 0"))
        page$hover(paste0("#", id))
        expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", handle)))
        before <- shape(hint)
        click(handle, sprintf("document.querySelector('%s') !== null", pin))
        after <- shape(pin)
        expect_lt(max(abs(after - before)), 1.01, label = paste(c(before, "->", after), collapse = " "))
      })
    }
  }

  it("still paints More at the bottom from --hovercraft-more-bg", {
    rest()
    page$hover("#d")
    button <- ".hovercraft-more-strip-hint:not([hidden]) .hovercraft-more-strip-button"
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", button)))
    expect_identical(
      page$evaluate(sprintf("getComputedStyle(document.querySelector('%s')).backgroundColor", button)),
      "rgb(0, 128, 0)"
    )
  })

  it("changes the fill of the top More under the pointer", {
    rest()
    page$hover("#e")
    expect_true(page$wait_until(sprintf("document.querySelector('%s %s') !== null", hint, slot_more)))
    fill <- function() {
      page$settle()
      page$evaluate(sprintf("getComputedStyle(document.querySelector('%s %s')).backgroundColor", hint, slot_more))
    }
    resting <- fill()
    at <- page$centre(paste(hint, slot_more))
    page$mouse(at[[1]], at[[2]])
    expect_false(identical(fill(), resting))
  })

  it("goes by Tab through a field of the long form before it reaches More at the bottom", {
    rest()
    page$evaluate("document.getElementById('i').focus()")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    page$press("m", wait = 0)
    expect_true(page$wait_until(sprintf("document.querySelector('%s #typed') !== null", pin)))
    page$evaluate(sprintf("document.querySelector('%s .%s-close').focus(); 0", pin, css))
    at <- "document.activeElement.id || document.activeElement.className.split(' ')[0]"
    step <- function(shift = FALSE) {
      page$evaluate("window.hcFrom = document.activeElement; 0")
      page$press("Tab", shift = shift, until = "document.activeElement !== window.hcFrom")
      page$settle()
      page$evaluate(at)
    }
    expect_identical(c(step(), step()), c("typed", "hovercraft-more-strip-button"))
    expect_identical(step(shift = TRUE), "typed")
  })

  it("shows the hint and its pin button at once when the reader asks for reduced motion", {
    rest()
    page$emulate("prefers-reduced-motion", "reduce")
    withr::defer(page$emulate("prefers-reduced-motion", "no-preference"))
    page$hover("#a")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", handle)))
    expect_identical(
      page$evaluate(sprintf(
        "(() => { const h = document.querySelector('%s'); return [getComputedStyle(h).opacity, getComputedStyle(h.closest('.%s')).opacity, h.getAnimations().length].join(' '); })()",
        handle,
        css
      )),
      "1 1 0"
    )
    expect_identical(page$problems(), character())
  })
})
