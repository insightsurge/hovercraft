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
    htmltools::tags$style(".hc-more-strip-button { --hc-more-bg: rgb(0, 128, 0); }"),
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
      style = tip_style(theme = tip_theme(buttons = tip_box(colour = c("#b91c1c", dark = "#fca5a5"))))
    ),
    item("g", "Own word", top = 440L, left = 40L, labels = c(pin = "Keep")),
    item(
      "h",
      "Themed More",
      top = 440L,
      left = 500L,
      more = tip_more("Long words.", where = "top"),
      style = tip_style(theme = tip_theme(more = tip_box(colour = c("#1d4ed8", dark = "#93c5fd"))))
    ),
    item(
      "i",
      "Typed",
      top = 560L,
      left = 40L,
      more = tip_more(htmltools::HTML('<input id="typed" type="text" aria-label="Note">'))
    )
  )
  page <- local_page(file)
  css <- engine_names()$css
  handle <- sprintf("%s .%s-handle", hint_css(), css)
  slot_more <- ".hc-more-slot"
  # The class names of the slot's buttons, in order.
  slot_of <- function(box) {
    page$evaluate(sprintf(
      "[...document.querySelectorAll('%s .%s-buttons > *')].map((b) => [...b.classList].find((c) => c !== '%s-button') ?? '').join(' ')",
      box,
      css,
      css
    ))
  }

  it("draws the handle in the hint of an item that can pin, which pins it without a click on the item", {
    page$reset()
    page$hover("#a")
    page$wait_for(handle)
    expect_identical(page$attr(handle, "aria-label"), "Pin")
    expect_identical(page$attr(handle, "tabindex"), "-1")
    expect_identical(page$count(".hc-pin-strip"), 0L)
    page$click_at(handle, sprintf("document.querySelector('%s') !== null", pin_css()))
    expect_identical(slot_of(pin_css()), sprintf("%s-close", css))
  })

  it("pins with the P key while the pointer rests on the open hint and not on the item", {
    page$reset()
    page$hover("#a")
    page$wait_for(hint_css())
    # The pointer goes onto the hint, as a reader does to read it, or as a tip that slides in lands under a still pointer.
    at <- page$centre(hint_css())
    page$mouse(at[[1]], at[[2]])
    page$wait_until(sprintf(
      "document.querySelector('%s').matches(':hover') && !document.getElementById('a').matches(':hover')",
      hint_css()
    ))
    page$press("p", wait = 0)
    page$wait_pinned()
    expect_true(page$evaluate(sprintf(
      "document.querySelector('%s').textContent.includes('Plain pin says')",
      pin_css()
    )))
  })

  it("keeps More at the bottom by default, in the hint and the pin, and out of the corner", {
    page$reset()
    page$hover("#d")
    page$wait_for(".hc-more-strip-hint:not([hidden])")
    expect_identical(page$count(slot_more), 0L)
    expect_identical(slot_of(hint_css()), sprintf("%s-handle", css))
    page$click_at(handle, sprintf("document.querySelector('%s') !== null", pin_css()))
    page$wait_for(".hc-more-strip:not([hidden])")
    expect_identical(slot_of(pin_css()), sprintf("%s-close", css))
  })

  it("puts More in the corner with where = \"top\", the same count in the hint and the pin", {
    page$reset()
    page$hover("#e")
    page$wait_for(sprintf("%s %s", hint_css(), slot_more))
    expect_identical(slot_of(hint_css()), sprintf("hc-more-slot %s-handle", css))
    expect_identical(page$attr(paste(hint_css(), slot_more), "aria-label"), "More")
    expect_identical(page$attr(paste(hint_css(), slot_more), "aria-expanded"), "false")
    expect_identical(page$evaluate("document.querySelector('.hc-more-strip:not([hidden])') === null"), TRUE)
    expect_identical(page$attr(hint_css(), "data-buttons"), "corner")
    long <- "Long words for the top."
    shows <- function(box, has = "true") {
      sprintf("document.querySelector('%s')?.textContent.includes('%s') === %s", box, long, has)
    }
    page$click_at(paste(hint_css(), slot_more), shows(hint_css()))
    expect_identical(page$attr(paste(hint_css(), slot_more), "aria-label"), "Less")
    expect_identical(page$attr(paste(hint_css(), slot_more), "aria-expanded"), "true")
    page$click_at(handle, shows(pin_css()))
    expect_identical(slot_of(pin_css()), sprintf("hc-more-slot %s-close", css))
    expect_identical(page$count(".hc-more-strip:not([hidden])"), 0L)
    page$click_at(paste(pin_css(), slot_more), shows(pin_css(), "false"))
    expect_identical(page$attr(paste(pin_css(), slot_more), "aria-label"), "More")
  })

  it("keeps the keyboard focus on More in a pinned tip when the tip is drawn again", {
    page$reset()
    page$focus("#e")
    page$wait_for(hint_css())
    page$press("p", wait = 0)
    page$wait_pinned()
    page$focus(sprintf("%s %s", pin_css(), slot_more))
    # The M key, not Enter: the helper's key press gives a button no click of its own.
    page$press("m", wait = 0)
    page$wait_until(sprintf(
      "document.activeElement?.classList.contains('hc-more-slot') && document.activeElement.getAttribute('aria-expanded') === 'true'"
    ))
    # One Escape closes the tip from there: an open More is not a list that takes the key.
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("colours the handle by the theme's buttons block", {
    page$reset()
    page$hover("#f")
    page$wait_for(handle)
    expect_identical(
      page$style(handle, "color"),
      "rgb(185, 28, 28)"
    )
  })

  it("colours the top More by the theme's more block", {
    page$reset()
    page$hover("#h")
    page$wait_for(sprintf("%s %s", hint_css(), slot_more))
    expect_identical(
      page$style(sprintf("%s %s", hint_css(), slot_more), "color"),
      "rgb(29, 78, 216)"
    )
  })

  it("reaches the top More with Tab in a pinned tip", {
    page$reset()
    page$focus("#e")
    page$wait_for(hint_css())
    page$press("p", wait = 0)
    page$wait_pinned()
    on_more <- "document.activeElement?.classList.contains('hc-more-slot')"
    # The pin's own order: at most one press for each of its stops.
    for (i in 1:4) {
      if (isTRUE(page$evaluate(on_more))) {
        break
      }
      page$press("Tab", wait = 0)
      page$settle()
    }
    page$wait_until(on_more)
  })

  it("still paints More at the bottom from --hc-more-bg", {
    page$reset()
    page$hover("#d")
    button <- ".hc-more-strip-hint:not([hidden]) .hc-more-strip-button"
    page$wait_for(button)
    expect_identical(
      page$style(button, "backgroundColor"),
      "rgb(0, 128, 0)"
    )
  })

  it("changes the fill of the top More under the pointer", {
    page$reset()
    page$hover("#e")
    page$wait_for(sprintf("%s %s", hint_css(), slot_more))
    fill <- function() {
      page$settle()
      page$style(sprintf("%s %s", hint_css(), slot_more), "backgroundColor")
    }
    resting <- fill()
    at <- page$centre(paste(hint_css(), slot_more))
    page$mouse(at[[1]], at[[2]])
    expect_false(identical(fill(), resting))
  })

  it("goes by Tab through a field of the long form before it reaches More at the bottom", {
    page$reset()
    page$focus("#i")
    page$wait_for(hint_css())
    page$press("p", wait = 0)
    page$wait_pinned()
    page$press("m", wait = 0)
    page$wait_for(sprintf("%s #typed", pin_css()))
    page$focus(sprintf("%s .%s-close", pin_css(), css))
    at <- "document.activeElement.id || document.activeElement.className.split(' ')[0]"
    step <- function(shift = FALSE) {
      page$evaluate("window.hcFrom = document.activeElement; 0")
      page$press("Tab", shift = shift, until = "document.activeElement !== window.hcFrom")
      page$settle()
      page$evaluate(at)
    }
    expect_identical(c(step(), step()), c("typed", "hc-more-strip-button"))
    expect_identical(step(shift = TRUE), "typed")
  })
})
