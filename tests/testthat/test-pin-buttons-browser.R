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
  page <- local_page(file, environment())
  css <- engine_names()$css
  hint <- sprintf(".%s:not(.%s-pin):not([hidden])", css, css)
  pin <- sprintf(".%s.%s-pin:not([hidden])", css, css)
  handle <- sprintf("%s .%s-handle", hint, css)
  slot_more <- ".hc-more-slot"
  rest <- function() {
    # Through the engine's door: Escape in a field of a pinned tip is the field's first.
    page$evaluate(sprintf("window.%s?.close(); 0", engine_names()$global))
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
    expect_identical(count(".hc-pin-strip"), 0L)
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

  it("pins with the P key while the pointer rests on the open hint and not on the item", {
    rest()
    page$hover("#a")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
    # The pointer goes onto the hint, as a reader does to read it, or as a tip that slides in lands under a still pointer.
    at <- page$centre(hint)
    page$mouse(at[[1]], at[[2]])
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s').matches(':hover') && !document.getElementById('a').matches(':hover')",
      hint
    )))
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    expect_true(page$evaluate(sprintf("document.querySelector('%s').textContent.includes('Plain pin says')", pin)))
  })

  it("keeps More at the bottom by default, in the hint and the pin, and out of the corner", {
    rest()
    page$hover("#d")
    expect_true(page$wait_until("document.querySelector('.hc-more-strip-hint:not([hidden])') !== null"))
    expect_identical(count(slot_more), 0L)
    expect_identical(slot_of(hint), sprintf("%s-handle", css))
    click(handle, sprintf("document.querySelector('%s') !== null", pin))
    expect_true(page$wait_until("document.querySelector('.hc-more-strip:not([hidden])') !== null"))
    expect_identical(slot_of(pin), sprintf("%s-close", css))
  })

  it("puts More in the corner with where = \"top\", the same count in the hint and the pin", {
    rest()
    page$hover("#e")
    expect_true(page$wait_until(sprintf("document.querySelector('%s %s') !== null", hint, slot_more)))
    expect_identical(slot_of(hint), sprintf("hc-more-slot %s-handle", css))
    expect_identical(attribute(paste(hint, slot_more), "aria-label"), "More")
    expect_identical(attribute(paste(hint, slot_more), "aria-expanded"), "false")
    expect_identical(page$evaluate("document.querySelector('.hc-more-strip:not([hidden])') === null"), TRUE)
    expect_identical(attribute(hint, "data-buttons"), "corner")
    long <- "Long words for the top."
    shows <- function(box, has = "true") {
      sprintf("document.querySelector('%s')?.textContent.includes('%s') === %s", box, long, has)
    }
    click(paste(hint, slot_more), shows(hint))
    expect_identical(attribute(paste(hint, slot_more), "aria-label"), "Less")
    expect_identical(attribute(paste(hint, slot_more), "aria-expanded"), "true")
    click(handle, shows(pin))
    expect_identical(slot_of(pin), sprintf("hc-more-slot %s-close", css))
    expect_identical(count(".hc-more-strip:not([hidden])"), 0L)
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
      "document.activeElement?.classList.contains('hc-more-slot') && document.activeElement.getAttribute('aria-expanded') === 'true'"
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
    on_more <- "document.activeElement?.classList.contains('hc-more-slot')"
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

  it("still paints More at the bottom from --hc-more-bg", {
    rest()
    page$hover("#d")
    button <- ".hc-more-strip-hint:not([hidden]) .hc-more-strip-button"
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
    expect_identical(c(step(), step()), c("typed", "hc-more-strip-button"))
    expect_identical(step(shift = TRUE), "typed")
  })

  it("shows the hint and its pin button at once when the reader asks for reduced motion", {
    rest()
    page$emulate("prefers-reduced-motion", "reduce")
    withr::defer(page$emulate("prefers-reduced-motion", "no-preference"))
    # An animation or transition on the button can be over by the time it is read: count the ones it is given, or one
    # inside it, as they start (a script's `animate()` call, a CSS transition or animation).
    page$evaluate(sprintf(
      paste0(
        "window.__animate = Element.prototype.animate; window.__handle_animations = 0;",
        " window.__own = (node) => node?.closest?.('.%s-handle');",
        " Element.prototype.animate = function (frames, options) {",
        "   if (window.__own(this)) window.__handle_animations += 1;",
        "   return window.__animate.call(this, frames, options);",
        " };",
        " window.__handle_started = (event) => { if (window.__own(event.target)) window.__handle_animations += 1; };",
        " for (const type of ['transitionrun', 'animationstart']) document.addEventListener(type, window.__handle_started, true);",
        " 0"
      ),
      css
    ))
    withr::defer(page$evaluate(paste0(
      "Element.prototype.animate = window.__animate ?? Element.prototype.animate;",
      " for (const type of ['transitionrun', 'animationstart'])",
      " document.removeEventListener(type, window.__handle_started, true); 0"
    )))
    page$hover("#a")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", handle)))
    expect_identical(
      page$evaluate(sprintf(
        "(() => { const h = document.querySelector('%s'); return [getComputedStyle(h).opacity, getComputedStyle(h.closest('.%s')).opacity, window.__handle_animations + h.getAnimations({ subtree: true }).length].join(' '); })()",
        handle,
        css
      )),
      "1 1 0"
    )
    expect_identical(page$problems(), character())
  })
})

# The button area holds one, three and four buttons (#299): up to three sit in the corner beside the title, four take a row
# of their own above it, in the hint and the pinned tip alike, and none overlaps another or the title. Extra buttons come
# through the engine's public slot door; the drawn result is what is checked.
describe("the number of buttons in a tip's button area", {
  path <- page_file(
    use_hovercraft(),
    place(
      tip_on(
        htmltools::tags$button(id = "item", "Item"),
        template = tip_template(tip_title("A title that runs long enough to wrap onto a second line of the tip")),
        record = list(x = 1),
        pin = TRUE
      ),
      "top: 60px; left: 300px;"
    )
  )
  page <- local_page(path, environment())
  css <- engine_names()$css
  hint <- sprintf(".%s:not(.%s-pin):not([hidden])", css, css)
  pin <- sprintf(".%s-pin:not([hidden])", css)
  # The buttons' layout in one tip box: how its button area is laid out, how many buttons there are, whether any overlaps
  # another, whether they all sit inside the box, and whether the buttons are clear of the title.
  layout <- function(box) {
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const tip = document.querySelector('%1$s'); const area = tip.querySelector('.%2$s-buttons');",
        " const rects = [...area.querySelectorAll('.%2$s-button')].map((b) => b.getBoundingClientRect());",
        " const box = tip.getBoundingClientRect(); const title = tip.querySelector('.%2$s-title').getBoundingClientRect();",
        " const apart = (a, b) => a.right <= b.left + 0.5 || b.right <= a.left + 0.5 || a.bottom <= b.top + 0.5 || b.bottom <= a.top + 0.5;",
        " const overlap = rects.some((a, i) => rects.some((b, j) => j > i && !apart(a, b)));",
        " const inside = rects.every((r) => r.left >= box.left - 1 && r.right <= box.right + 1 && r.top >= box.top - 1);",
        " const clear = rects.every((r) => apart(r, title));",
        " const above = rects.every((r) => r.bottom <= title.top + 1);",
        " return JSON.stringify({ layout: tip.getAttribute('data-buttons'), count: rects.length, overlap, inside, clear, above }); })()"
      ),
      box,
      css
    )))
  }
  extra <- function(n) {
    page$evaluate(sprintf("window.__extra = %d; 0", n))
  }

  it("registers stand-in buttons through the engine's slot door", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    page$evaluate(sprintf(
      paste0(
        "window.__extra = 0; window.%s.slotButtons('standin', () => Array.from({ length: window.__extra }, (_, i) => {",
        " const b = document.createElement('button'); b.type = 'button'; b.textContent = 'x'; b.setAttribute('aria-label', 'Extra ' + i);",
        " return b; })); 0"
      ),
      engine_names()$global
    ))
    expect_true(page$wait_until(sprintf("typeof window.%s.slotButtons === 'function'", engine_names()$global)))
  })

  for (case in list(
    list(n = 0L, buttons = 1L, area = "corner"),
    list(n = 2L, buttons = 3L, area = "corner"),
    list(n = 3L, buttons = 4L, area = "row")
  )) {
    local({
      case <- case
      it(
        sprintf(
          "holds %d buttons in the %s, in the hint and the pin, clear of each other and of the title",
          case$buttons,
          case$area
        ),
        {
          page$mouse(1, 1)
          expect_true(bench_close_tips(page))
          extra(case$n)
          page$hover("#item")
          expect_true(page$wait_pin_button())
          got <- layout(hint)
          expect_identical(c(got$layout, got$count), c(case$area, case$buttons), label = "the hint")
          expect_false(got$overlap)
          expect_true(got$inside)
          expect_true(got$clear)
          if (case$area == "row") {
            expect_true(got$above)
          }
          page$press("p", wait = 0)
          expect_true(page$wait_pinned())
          page$settle()
          got <- layout(pin)
          expect_identical(c(got$layout, got$count), c(case$area, case$buttons), label = "the pinned tip")
          expect_false(got$overlap)
          expect_true(got$inside)
          expect_true(got$clear)
          page$press("Escape", wait = 0)
          expect_true(page$wait_unpinned())
        }
      )
    })
  }
})

# A pinned tip taller than the window scrolls in its frame and clips nothing (#299): the four buttons stay in view and apart
# from each other, Close can be reached, and the last line of a long body can be scrolled to. Both with the default look
# and with a preset that puts the buttons half outside the tip's edge.
describe("a tall pinned tip with four buttons", {
  body <- paste(sprintf("Line %d of a long body.", 1:70), collapse = "\n\n")
  for (look in list(
    list(name = "the default look", style = NULL),
    list(name = "modern, with the buttons over the edge", style = "modern")
  )) {
    local({
      look <- look
      path <- page_file(
        use_hovercraft(),
        place(
          tip_on(
            htmltools::tags$button(id = "item", "Item"),
            template = tip_template(tip_title("A tall tip"), tip_text(body)),
            record = list(x = 1),
            pin = TRUE,
            style = look$style
          ),
          "top: 80px; left: 300px;"
        )
      )
      page <- local_page(path, environment())
      css <- engine_names()$css
      pin <- sprintf(".%s-pin:not([hidden])", css)
      state <- function() {
        jsonlite::fromJSON(page$evaluate(sprintf(
          paste0(
            "(() => { const tip = document.querySelector('%1$s'); const frame = tip.querySelector('.%2$s-scroll');",
            " const buttons = [...tip.querySelectorAll('.%2$s-button')];",
            " const rects = buttons.map((b) => b.getBoundingClientRect());",
            " const apart = (a, b) => a.right <= b.left + 0.5 || b.right <= a.left + 0.5 || a.bottom <= b.top + 0.5 || b.bottom <= a.top + 0.5;",
            " const overlap = rects.some((a, i) => rects.some((b, j) => j > i && !apart(a, b)));",
            " const seen = buttons.every((b) => { const r = b.getBoundingClientRect();",
            " const at = document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2); return at === b || b.contains(at); });",
            " const inView = rects.every((r) => r.left >= 0 && r.top >= 0 && r.right <= innerWidth && r.bottom <= innerHeight);",
            " const last = [...tip.querySelectorAll('.%2$s-text p')].at(-1).getBoundingClientRect();",
            " const f = frame.getBoundingClientRect();",
            " return JSON.stringify({ count: buttons.length, overlap, seen, inView, box: tip.getBoundingClientRect().height,",
            " scrolls: frame.scrollHeight > frame.clientHeight + 1, window: innerHeight, top: frame.scrollTop,",
            " lastShown: last.bottom <= f.bottom + 1 && last.top >= f.top - 1, rects }); })()"
          ),
          pin,
          css
        )))
      }
      it(paste("keeps every button in view and clear of the others, with the body scrolling, in", look$name), {
        expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
        page$evaluate(sprintf(
          paste0(
            "window.%s.slotButtons('standin', () => [0, 1, 2].map((i) => { const b = document.createElement('button');",
            " b.type = 'button'; b.textContent = 'x'; b.setAttribute('aria-label', 'Extra ' + i); return b; })); 0"
          ),
          engine_names()$global
        ))
        page$hover("#item")
        expect_true(page$wait_pin_button())
        page$press("p", wait = 0)
        expect_true(page$wait_pinned())
        page$settle()
        got <- state()
        expect_identical(got$count, 4L)
        expect_false(got$overlap)
        expect_true(got$seen, label = "each button is the element at its own centre")
        expect_true(got$inView, label = "each button is inside the window")
        expect_lte(got$box, got$window)
        expect_true(got$scrolls, label = "the body scrolls in its frame")
      })

      it(
        paste(
          "keeps the buttons in place and reaches the last line when the body is scrolled to its end, in",
          look$name
        ),
        {
          before <- state()
          page$evaluate(sprintf(
            "(() => { const f = document.querySelector('%s .%s-scroll'); f.scrollTop = f.scrollHeight; })()",
            pin,
            css
          ))
          expect_true(page$wait_until(sprintf(
            "(() => { const f = document.querySelector('%s .%s-scroll'); return f.scrollTop + f.clientHeight >= f.scrollHeight - 1; })()",
            pin,
            css
          )))
          after <- state()
          expect_true(after$lastShown, label = "the last line is shown")
          expect_identical(after$rects, before$rects, label = "the buttons did not move with the body")
          expect_true(after$seen)
          expect_false(after$overlap)
        }
      )

      it(paste("closes with the Close button in", look$name), {
        page$evaluate(sprintf("document.querySelector('%s .%s-close').click(); 0", pin, css))
        expect_true(page$wait_unpinned())
      })
    })
  }
})
