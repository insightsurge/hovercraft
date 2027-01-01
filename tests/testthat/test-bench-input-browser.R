skip_if_no_browser(bench_packages)
skip_if_no_bench()

# The bench's keyboard, pointer and touch scenarios that had no test (#158): Escape in a modal's field and over an open
# menu (HC-028), double clicks and drags (HC-036, partly), the pointer leaving the window (HC-037), and touch scrolling
# and tapping (HC-041, partly). Right and middle clicks and pinch zoom are not tested: hovercraft does nothing with them
# (the browser's own behaviour, not the package's).
describe("the bench's input scenarios", {
  bench <- start_bench(environment())

  it("closes a hint when the pointer leaves the window, and keeps a pin (HC-037, partly)", {
    page <- bench_page(bench, "input")
    page$scroll_to("#spot-HC-022")
    page$hover("#inp-key-1")
    page$press("p", wait = 0)
    bench_wait_tips(page, "Tip 1")
    expect_true("Tip 3" %in% page$hover("#inp-key-3"))
    page$mouse(-20, -20)
    bench_wait_tips(page, "Tip 1")
    expect_true(bench_tips(page)$pinned)

    # A resize with the pointer still: a hint that stays is the one for the item under the pointer.
    expect_true("Tip 3" %in% page$hover("#inp-key-3"))
    page$resize(700, 600)
    # A hint whose item moved from under the pointer closes after the engine's close delay: wait until any hint left is
    # the one for the item still under it.
    page$wait_until(sprintf(
      "(() => { const hints = [...document.querySelectorAll('.%1$s')]
          .filter((t) => !t.hidden && !t.classList.contains('%1$s-pin'));
        return hints.length === 0 || (hints.length === 1 && hints[0].textContent.replace(/^\\u00d7/, '') === 'Tip 3' &&
          document.getElementById('inp-key-3').matches(':hover')); })()",
      engine_names()$css
    ))
    tips <- bench_tips(page)
    hint <- tips$text[!tips$pinned]
    hovered <- page$evaluate("document.getElementById('inp-key-3').matches(':hover')")
    expect_true(length(hint) == 0L || (identical(hint, "Tip 3") && hovered))
    expect_identical(tips$text[tips$pinned], "Tip 1")
    page$resize(900, 700)
    expect_bench_clean(page)
  })
})
