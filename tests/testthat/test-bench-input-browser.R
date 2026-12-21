skip_if_no_browser(bench_packages)
skip_if_no_bench()

# The bench's keyboard, pointer and touch scenarios that had no test (#158): Escape in a modal's field and over an open
# menu (HC-028), double clicks and drags (HC-036, partly), the pointer leaving the window (HC-037), and touch scrolling
# and tapping (HC-041, partly). Right and middle clicks and pinch zoom are not tested: hovercraft does nothing with them
# (the browser's own behaviour, not the package's).
describe("the bench's input scenarios", {
  bench <- start_bench(environment())

  # Presses and releases a mouse button at a point; `clicks = 2` is the second click of a double click.
  press_button <- function(page, at, button, clicks = 1L) {
    page$front()
    for (type in c("mousePressed", "mouseReleased")) {
      page$session$Input$dispatchMouseEvent(type = type, x = at[[1]], y = at[[2]], button = button, clickCount = clicks)
    }
  }
  pins_open <- function(page) {
    page$evaluate(sprintf("document.querySelectorAll('.%s-pin:not([hidden])').length", tip_names()$css))
  }

  it("closes a tip with Escape before the modal or the menu it sits in, and a later Escape closes those (HC-028)", {
    page <- bench_page(bench, "input")
    bench_scroll_to(page, "#spot-HC-028")
    page$evaluate("Shiny.setInputValue('inp_modal', 1, { priority: 'event' }); 0")
    expect_true(page$wait_until("document.querySelector('.modal.show #inp_modal_field') !== null"))
    page$settle()
    page$press("Tab", wait = 0)
    expect_true(page$wait_until("document.activeElement?.id === 'inp_modal_field'"))
    expect_true(bench_wait_tips(page, "The field's tip"))
    page$press("Escape", wait = 0)
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not([hidden])') === null", tip_names()$css)))
    expect_true(page$evaluate("document.querySelector('.modal.show') !== null"))
    expect_identical(page$evaluate("document.activeElement.id"), "inp_modal_field")
    page$press("Escape", wait = 0)
    expect_true(page$wait_until("document.getElementById('shiny-modal') === null"))

    page$settle()
    menu_open <- "document.querySelector('#inp-menu + .dropdown-menu').classList.contains('show')"
    page$click("#inp-menu", wait = 0, opens = FALSE) # a menu button with no tip
    expect_true(page$wait_until(menu_open))
    expect_identical(page$hover("#inp-near-menu"), "Open me over the menu")
    page$press("Escape", wait = 0)
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not([hidden])') === null", tip_names()$css)))
    expect_true(page$evaluate(menu_open))
    page$press("Escape", wait = 0)
    expect_true(page$wait_until(paste0("!", menu_open)))
    expect_bench_clean(page)
  })

  it("pins at most once on a double click, and keeps a pin through a drag that ends outside it (HC-036, partly)", {
    page <- bench_page(bench, "input")
    bench_scroll_to(page, "#inp-travel")
    # Right and middle clicks are not checked: hovercraft does nothing with them (on Windows a middle click once left the
    # next hover with no pin button, #102's CI). Tests cover the inputs hovercraft handles.
    since <- page$mark()
    expect_identical(page$hover("#inp-travel"), "Move onto me and my button")
    pin <- page$centre(".hc-tip-handle")
    page$mouse(pin[[1]], pin[[2]])
    press_button(page, pin, "left")
    press_button(page, pin, "left", clicks = 2L)
    page$settle()
    page$hold(0.7) # the engine's close delay: a second pin node would show by now
    # The first click pins; the second lands where the hint's button was, outside the pin, and closes it. Never two pins.
    expect_lte(pins_open(page), 1L)
    events <- bench_tip_events(page, since)
    expect_identical(sum(startsWith(events, "pinned inp_travel_tip")), 1L)

    # A press inside a pinned tip, a drag and a release outside it keeps the pin (#167); a plain click out there still
    # closes it (reason "outside"), so the drag is not simply outside the engine's reach.
    expect_true(bench_close_tips(page))
    bench_scroll_to(page, "#inp-targets")
    page$hover("#inp-targets")
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    page$settle()
    tip <- bench_tips(page)
    inside <- c(tip$left + 14, tip$top + 14)
    outside <- c(min(tip$right + 120, 880), min(tip$bottom + 120, 680))
    since <- page$mark()
    page$front()
    page$session$Input$dispatchMouseEvent(
      type = "mousePressed",
      x = inside[[1]],
      y = inside[[2]],
      button = "left",
      buttons = 1L,
      clickCount = 1L
    )
    for (step in 1:5) {
      page$front()
      page$session$Input$dispatchMouseEvent(
        type = "mouseMoved",
        x = inside[[1]] + (outside[[1]] - inside[[1]]) * step / 5,
        y = inside[[2]] + (outside[[2]] - inside[[2]]) * step / 5,
        button = "left",
        buttons = 1L
      )
    }
    page$front()
    page$session$Input$dispatchMouseEvent(
      type = "mouseReleased",
      x = outside[[1]],
      y = outside[[2]],
      button = "left",
      buttons = 0L,
      clickCount = 1L
    )
    page$settle()
    expect_identical(pins_open(page), 1L)
    expect_false(any(grepl("^closed inp_targets_tip", bench_tip_events(page, since))))
    press_button(page, outside, "left")
    expect_true(page$wait_unpinned())
    expect_true(any(grepl("^closed inp_targets_tip outside", bench_tip_events(page, since))))
    expect_bench_clean(page)
  })

  it("closes a hint when the pointer leaves the window, and keeps a pin (HC-037, partly)", {
    page <- bench_page(bench, "input")
    bench_scroll_to(page, "#spot-HC-022")
    page$hover("#inp-key-1")
    page$press("p", wait = 0)
    expect_true(bench_wait_tips(page, "Tip 1"))
    expect_true("Tip 3" %in% page$hover("#inp-key-3"))
    page$mouse(-20, -20)
    expect_true(bench_wait_tips(page, "Tip 1"))
    expect_true(bench_tips(page)$pinned)

    # A resize with the pointer still: a hint that stays is the one for the item under the pointer.
    expect_true("Tip 3" %in% page$hover("#inp-key-3"))
    page$resize(700, 600)
    # A hint whose item moved from under the pointer closes after the engine's close delay: wait until any hint left is
    # the one for the item still under it.
    expect_true(page$wait_until(sprintf(
      "(() => { const hints = [...document.querySelectorAll('.%1$s')]
          .filter((t) => !t.hidden && !t.classList.contains('%1$s-pin'));
        return hints.length === 0 || (hints.length === 1 && hints[0].textContent.replace(/^\\u00d7/, '') === 'Tip 3' &&
          document.getElementById('inp-key-3').matches(':hover')); })()",
      tip_names()$css
    )))
    tips <- bench_tips(page)
    hint <- tips$text[!tips$pinned]
    hovered <- page$evaluate("document.getElementById('inp-key-3').matches(':hover')")
    expect_true(length(hint) == 0L || (identical(hint, "Tip 3") && hovered))
    expect_identical(tips$text[tips$pinned], "Tip 1")
    page$resize(900, 700)
    expect_bench_clean(page)
  })

  it("closes a tapped hint on a touch scroll, and taps a click tip open then shut (HC-041, partly)", {
    page <- bench_page(bench, "input")
    withr::defer(page$session$Emulation$setTouchEmulationEnabled(enabled = FALSE))
    bench_scroll_to(page, "#inp-touch")
    tap <- function(selector) {
      at <- c(bench_rect(page, selector)$left + 10, page$centre(selector)[[2]])
      page$touch_tap(at[[1]], at[[2]])
    }
    tap("#inp-touch")
    expect_true(bench_wait_tips(page, "A tap shows me"))
    page$front()
    page$session$Input$synthesizeScrollGesture(
      x = 450,
      y = 500,
      yDistance = -200,
      gestureSourceType = "touch",
      speed = 2000
    )
    page$settle()
    # The finger landing away from the item is a tap away: the hint closes, none is left over empty space.
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not([hidden])') === null", tip_names()$css)))

    expect_true(bench_close_tips(page))

    # A click tip on a touch screen: the first tap opens it short; a second tap closes it (the help page of tip_more()
    # says so: use the default button there), never the long form on its own.
    bench_scroll_to(page, "#inp-click")
    tap("#inp-click")
    expect_true(bench_wait_tips(page, "Click me for the long form"))
    page$hold(0.5) # the first tap must not open the long form too: nothing happening has no signal
    expect_identical(bench_tips(page)$text, "Click me for the long form")
    tap("#inp-click")
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not([hidden])') === null", tip_names()$css)))
    page$touch_off()
    expect_bench_clean(page)
  })
})
