skip_if_no_browser(bench_packages)
skip_if_no_bench()

# The bench's layering scenarios that had no test (#158): a tip in a native dialog and in an offcanvas (HC-004), and a
# Shiny modal opening over pinned tips (HC-052, whose spot is on the host tab; the layering tab's modal has the
# pinnable item inside it that the scenario needs).
describe("the bench's layering scenarios", {
  bench <- start_bench(environment())

  it("keeps the page's pins through a modal and closes the modal's own pin with it (HC-052)", {
    page <- bench_page(bench, "layering", list(max_pins = 2))
    bench_scroll_to(page, "#spot-HC-001")
    page$hover("#lay-a")
    page$press("p", wait = 0)
    expect_true(bench_wait_tips(page, "A's tip"))
    since <- page$mark()

    # The server opens the modal (as an observer or a timer would): a reader's click on the page's button would be a
    # click away, which closes a pin by design (reason "outside").
    page$evaluate("Shiny.setInputValue('lay_modal', 1, { priority: 'event' }); 0")
    expect_true(page$wait_until("document.querySelector('.modal.show #lay-modal-btn') !== null"))
    page$settle()
    # The page's pin stays open, but under the backdrop (#165): nothing of it is on top at its own centre, so a click
    # there reaches the backdrop and not the pin's buttons.
    expect_identical(bench_tips(page)$text, "A's tip")
    expect_false(bench_tips(page)$on_top)
    expect_true(page$evaluate(
      "(() => { const t = document.querySelector('.hc-tip-pin:not([hidden])'); const r = t.getBoundingClientRect();
        return t.contains(document.elementFromPoint(r.right - 8, r.top + 8)) === false; })()"
    ))

    expect_true("Above the backdrop" %in% page$hover("#lay-modal-btn"))
    page$press("p", wait = 0)
    expect_true(bench_wait_tips(page, c("A's tip", "Above the backdrop")))
    tips <- bench_tips(page)
    modal_tip <- tips[tips$text == "Above the backdrop", ]
    expect_true(modal_tip$pinned && modal_tip$on_top)
    expect_false(tips$on_top[tips$text == "A's tip"])

    page$evaluate("bootstrap.Modal.getInstance(document.getElementById('shiny-modal')).hide(); 0")
    expect_true(page$wait_until("document.getElementById('shiny-modal') === null"))
    expect_true(bench_wait_tips(page, "A's tip"))
    page$settle()
    tips <- bench_tips(page)
    expect_true(tips$pinned && tips$on_top)
    expect_false(any(grepl("lay_a_tip", bench_tip_events(page, since), fixed = TRUE)))
    expect_bench_clean(page)
  })
})
