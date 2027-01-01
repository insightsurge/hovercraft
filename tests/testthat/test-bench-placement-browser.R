skip_if_no_browser(bench_packages)
skip_if_no_bench()

# The bench's placement scenarios that had no test (#158): a pin in a scroll box (HC-010), a window resize with pins
# open (HC-011), enlarged text (HC-013, partly), and very long content (HC-014). Zoom levels and rotation are not
# tested: they reach hovercraft as a window resize, which the HC-011 test covers.
describe("the bench's placement scenarios", {
  bench <- start_bench(environment())
  # The tip's class and the pinned tip's class, from the engine's names.
  tip_css <- paste0(".", engine_names()$css)
  pin_css <- paste0(tip_css, "-pin")

  # Is every tip drawn (or every pinned one) inside a window of this size, with no sideways page scroll? A tip whose item
  # has scrolled out of the window is hidden, and the engine does not place it in the window.
  in_view <- function(page, width, height, pinned = FALSE) {
    tips <- bench_tips(page)
    tips <- tips[tips$drawn, , drop = FALSE]
    if (pinned) {
      tips <- tips[tips$pinned, , drop = FALSE]
    }
    page_width <- page$evaluate("document.documentElement.scrollWidth")
    nrow(tips) > 0L &&
      all(tips$left >= -0.5 & tips$top >= -0.5 & tips$right <= width + 0.5 & tips$bottom <= height + 0.5) &&
      page_width <= width
  }
  # Does the tip sit beside its item, above or below it without covering it, or as a bottom sheet?
  beside <- function(page, text, selector) {
    tips <- bench_tips(page)
    tip <- tips[tips$text == text, , drop = FALSE]
    item <- bench_rect(page, selector)
    nrow(tip) == 1L && (tip$side == "sheet" || tip$top >= item$bottom - 0.5 || tip$bottom <= item$top + 0.5)
  }
  # Presses the More (or Less) button on the pinned tip on show.
  press_more <- function(page) {
    page$click_now(".hc-more-strip-button")
    page$settle()
  }

  it("keeps a hint, a pin and its long form readable with large text (HC-013, partly)", {
    page <- bench_page(bench, "placement", list(max_pins = 2))
    page$evaluate("document.documentElement.style.fontSize = '32px'; 0")
    page$settle()
    bench_scroll_to(page, "#place-zoom")
    page$hover("#place-zoom")
    page$press("p", wait = 0)
    expect_true(bench_wait_tips(page, "A hint, a pin and a long form"))
    press_more(page)
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s:not([hidden])')?.textContent.includes('Line 10')",
      pin_css
    )))
    expect_true(in_view(page, 900, 700))
    # Off its item here too (#166): the long form is capped and scrolls, and the item stays visible.
    long_form <- bench_tips(page)
    long_form <- long_form[long_form$pinned & long_form$drawn, , drop = FALSE]
    item <- bench_rect(page, "#place-zoom")
    expect_identical(nrow(long_form), 1L)
    expect_true(long_form$top >= item$bottom - 0.5 || long_form$bottom <= item$top + 0.5)
    expect_bench_clean(page)
  })

  it("wraps a 500-character word and keeps a 60-line long form in the window (HC-014, partly)", {
    page <- bench_page(bench, "placement")
    bench_scroll_to(page, "#place-word")
    word <- strrep("Unbroken", 63L)
    expect_identical(page$hover("#place-word"), word)
    expect_true(in_view(page, 900, 700))
    wraps <- sprintf(
      "(() => { const t = document.querySelector('%s:not([hidden])'); return t.scrollWidth <= t.clientWidth; })()",
      tip_css
    )
    expect_true(page$evaluate(wraps))
    page$press("p", wait = 0)
    expect_true(bench_wait_tips(page, word))
    expect_true(in_view(page, 900, 700))
    expect_true(page$evaluate(wraps))
    expect_true(bench_close_tips(page))

    bench_scroll_to(page, "#place-sixty")
    page$hover("#place-sixty")
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    press_more(page)
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s:not([hidden])')?.textContent.includes('Line 60')",
      pin_css
    )))
    expect_true(in_view(page, 900, 700))
    # The long form scrolls inside the tip, so its last line can be reached.
    expect_true(page$evaluate(sprintf(
      "(() => { const t = document.querySelector('%s:not([hidden])');
        const s = [t, ...t.querySelectorAll('*')].find((n) => n.scrollHeight > n.clientHeight + 1 &&
          ['auto', 'scroll'].includes(getComputedStyle(n).overflowY));
        return s !== undefined; })()",
      pin_css
    )))
    expect_bench_clean(page)
  })
})
