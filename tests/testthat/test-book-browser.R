skip_if_no_browser("DT")

# hovercraft book in Chrome, one session from start to end: real pointer and keys, the server's answers, the ticks,
# the look of the page, Copy right after a change, the search, the checklist, and a phone's layout.
# A tip by its id, whether a section's step is ticked, and whether a section's log holds these words.
tip <- function(id) sprintf("[%s=\"%s\"]", engine_attribute("id"), id)
ticked <- function(plate, i) {
  sprintf("!!document.querySelector('[data-steps=\"%s\"] > li[data-i=\"%d\"].ck-done')", plate, i)
}
logged <- function(plate, words) {
  sprintf(
    "[...%s].some((li) => li.textContent.includes(%s))",
    js_find(sprintf("[data-log=\"%s\"] li", plate), all = TRUE),
    js_value(words)
  )
}

describe("hovercraft book in a browser", {
  page <- local_app(function() hovercraft_book(run = FALSE))
  page$resize(1440, 900)

  it("starts with every section's code from the server and nothing in the console", {
    page$wait_until(
      "!!window.Shiny?.shinyapp?.isConnected() && [...document.querySelectorAll('[data-code]')].every((p) => p.dataset.raw)"
    )
    expect_identical(page$count(".plate"), length(book_section_ids()))
    # The page's colours reach the server with no click: the dark-mode steps can tick on a dark system.
    page$wait_until("['light', 'dark'].includes(window.Shiny.shinyapp.$inputValues.page_mode)")
    expect_identical(page$problems(), character())
  })

  it("folds long code to its first lines, and opens it in place", {
    more <- "document.querySelector('#start .js-code-more')"
    folded <- "document.getElementById('start-code').classList.contains('is-folded')"
    expect_match(page$evaluate(paste0(more, ".textContent")), "^Show all [0-9]+ lines$")
    expect_true(page$evaluate(folded))
    # Short code shows whole, with no button.
    expect_true(page$evaluate("document.querySelector('#join .js-code-more').hidden"))
    page$evaluate(paste0(more, ".click()"))
    expect_false(page$evaluate(folded))
    expect_identical(page$evaluate(paste0(more, ".getAttribute('aria-expanded')")), "true")
    page$evaluate(paste0(more, ".click()"))
    expect_true(page$evaluate(folded))
  })

  it("logs a real hint and ticks the step it proves", {
    # The figures are drawn by the server a moment after the page.
    page$wait_for(tip("visits"))
    expect_length(page$hover(tip("visits")), 1L)
    page$wait_until(logged("start", "input$visits_hint"))
    page$wait_until(ticked("start", 2L))
    expect_match(page$text("#start .ck-said"), "ticked itself")
  })

  it("opens the title's tip in its own look, and logs it", {
    page$evaluate("window.scrollTo({ top: 0, behavior: 'instant' })")
    expect_length(page$hover(tip("hero")), 1L)
    page$wait_until(logged("start", "input$hero_hint"))
    page$wait_until(ticked("start", 0L))
    page$mouse(5, 5)
  })

  it("finds sections by the functions and arguments they show, and Escape clears the search", {
    visible <- "[...document.querySelectorAll('#toc a[data-plate]')].filter((a) => a.offsetParent).map((a) => a.dataset.plate)"
    page$focus("#toc-q")
    page$type("keep_alive")
    # A search opens every part with a match, not only the part being read.
    page$wait_until(sprintf("JSON.stringify(%s) === '[\"output\"]'", visible))
    page$type(" zzz")
    page$wait_text(".index .toc-none", is = "Nothing matches.")
    page$press("Escape", wait = 0)
    # Every section is back in the index, and only the part being read is open again.
    page$wait_until("[...document.querySelectorAll('#toc li')].every((li) => !li.hidden)")
    expect_false(page$evaluate("document.documentElement.classList.contains('toc-searching')"))
    expect_identical(page$text(".index .toc-none"), "")
    page$blur()
  })

  it("changes the look of every tip on the page, from the server, without a reload", {
    page$evaluate("window.bookLoaded = true; document.querySelector('#looks_preset input[value=editorial]').click()")
    attribute <- engine_attribute("preset")
    page$wait_attr("html", attribute, "editorial")
    expect_true(page$evaluate("window.bookLoaded === true"))
    # The code comes in its own server message, after the page's look: wait for it.
    page$wait_until(
      "(document.querySelector('[data-code=\"looks\"]').dataset.raw ?? '').includes('tip_style(\"editorial\"')"
    )
  })

  it("copies the code for a choice made just before Copy", {
    page$evaluate(paste(
      "window.copied = null;",
      "navigator.clipboard.writeText = async (text) => { window.copied = text; };",
      "document.querySelector('#placement_side input[value=top]').click();",
      "document.querySelector('#placement .js-copy').click();"
    ))
    page$wait_until("typeof window.copied === 'string'")
    expect_match(page$evaluate("window.copied"), "placement = \"top\"", fixed = TRUE)
    # The page colours in the looks sentence are not a choice of its code: Copy right after one still copies.
    page$evaluate(paste(
      "window.copied = null;",
      "document.querySelector('#looks .theme-set input[value=dark]').click();",
      "document.querySelector('#looks .js-copy').click();"
    ))
    page$wait_until("typeof window.copied === 'string'")
    expect_match(page$evaluate("window.copied"), "use_hovercraft(", fixed = TRUE)
    expect_identical(page$attr("html", "data-bs-theme"), "dark")
    page$wait_until("window.Shiny.shinyapp.$inputValues.page_mode === 'dark'")
    page$click_now("#looks .theme-set input[value=light]")
  })

  it("draws a plot in a pinned tip, keeps it when the tip closes, and says so", {
    page$scroll_to("#output")
    page$focus(tip("region_north"))
    page$press("p", wait = 0)
    page$wait_until(logged("output", "drawn for North"))
    page$wait_until(ticked("output", 0L))
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$focus(tip("region_north"))
    page$press("p", wait = 0)
    page$wait_until(logged("output", "kept for North"))
    page$wait_until(ticked("output", 1L))
    drawn <- "[...document.querySelectorAll('[data-log=\"output\"] li')].filter((li) => li.textContent.includes('drawn for North')).length"
    expect_identical(page$evaluate(drawn), 1L)
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("says drawn, not kept, when the plot was drawn for another region in between", {
    page$scroll_to("#output")
    # Every log line the server sends from now on (the page keeps only the newest 14, so they are counted here).
    page$evaluate(paste(
      "window.bookSeen = [];",
      "window.jQuery(document).on('shiny:message', (e) => {",
      "  const m = e.message?.custom?.['book-log'];",
      "  if (m) window.bookSeen.push(m.value);",
      "})"
    ))
    count <- function(words) sprintf("window.bookSeen.filter((v) => v.includes('%s')).length", words)
    # Coast first, so North's plot is drawn anew when North is pinned.
    page$focus(tip("region_coast"))
    page$press("p", wait = 0)
    page$wait_until(sprintf("%s > 0", count("drawn for Coast")))
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    drawn_before <- page$evaluate(count("drawn for North"))
    kept_before <- page$evaluate(count("kept for North"))
    page$focus(tip("region_north"))
    page$press("p", wait = 0)
    page$wait_until(sprintf("%s > %d", count("drawn for North"), drawn_before))
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    coast_before <- page$evaluate(count("drawn for Coast"))
    # Pinning Coast draws the shared plot for Coast; pinning North again must draw it again, not keep it.
    page$focus(tip("region_coast"))
    page$press("p", wait = 0)
    page$wait_until(sprintf("%s > %d", count("drawn for Coast"), coast_before))
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$focus(tip("region_north"))
    page$press("p", wait = 0)
    page$wait_until(sprintf("%s > %d", count("drawn for North"), drawn_before + 1L))
    page$hold(2) # North must not be drawn again: nothing happening has no signal
    expect_identical(page$evaluate(count("kept for North")), kept_before)
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    # Resting on Coast in between may or may not draw the plot for Coast, as Shiny decides; either way the log tells
    # the truth about North when it is pinned again: drawn, or kept, never both and never neither.
    drawn_now <- page$evaluate(count("drawn for North"))
    kept_now <- page$evaluate(count("kept for North"))
    page$hover(tip("region_coast"))
    page$hold(1) # Shiny may or may not draw the plot for Coast: either way, let it decide before moving on
    page$mouse(5, 5)
    page$focus(tip("region_north"))
    page$press("p", wait = 0)
    page$wait_until(sprintf(
      "%s > %d || %s > %d",
      count("drawn for North"),
      drawn_now,
      count("kept for North"),
      kept_now
    ))
    # Let the other counter move too, were it going to: "drawn and kept" must be caught, not only the first signal. No
    # signal says that nothing else comes, so this is a wait for time to pass, not for an event.
    page$hold(2)
    drew <- page$evaluate(count("drawn for North")) > drawn_now
    kept <- page$evaluate(count("kept for North")) > kept_now
    expect_true(xor(drew, kept))
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("loads every section in light and dark, at 1440 and 375 px, with nothing in the console", {
    figure <- function(id) {
      sprintf(
        "(() => { const f = document.getElementById('%s_figure'); return !!f && %s.some((a) => f.innerHTML.includes(a)); })()",
        id,
        jsonlite::toJSON(unname(unlist(engine_contract()$attributes)))
      )
    }
    # The page's colours on Auto, so they follow the system's.
    page$click_now(".index .theme-set input[value=auto]")
    for (width in c(1440L, 375L)) {
      page$resize(width, if (width > 1000L) 900L else 812L)
      for (scheme in c("light", "dark")) {
        page$emulate("prefers-color-scheme", scheme)
        page$wait_until(sprintf("document.documentElement.getAttribute('data-bs-theme') === '%s'", scheme))
        for (id in book_section_ids()) {
          page$scroll_to(paste0("#", id))
          expect_true(page$wait_until(figure(id)), info = paste(id, width, scheme))
          expect_lte(page$evaluate("document.documentElement.scrollWidth"), width)
        }
      }
    }
    page$emulate("prefers-color-scheme", "light")
    page$resize(1440, 900)
    expect_identical(page$problems(), character())
  })

  it("does not tick a step when the page pins a tip again", {
    page$scroll_to("#pins")
    page$focus(tip("col_wait_min"))
    page$press("p", wait = 0)
    page$wait_until(ticked("pins", 1L))
    # A new look closes the pinned tip and pins it again, both by the page: no close step ticks.
    page$click_now("#looks_preset input[value=dense]")
    page$wait_until(logged("pins", "\"host\""))
    # The page pins the tip again a frame after it closed it: Escape before that closes nothing (#244).
    page$wait_pinned()
    expect_false(page$evaluate(ticked("pins", 4L)))
    expect_false(page$evaluate(ticked("pins", 2L)))
    page$press("Escape", wait = 0)
    page$wait_until(ticked("pins", 4L))
  })

  it("opens a tip from the server, and the hint input says the host did it", {
    page$scroll_to("#server")
    # A hint the pointer opens and closes is not the step "stays open until Hide, Escape or another tip".
    page$hover(tip("onboarding"))
    page$mouse(5, 5)
    page$wait_until(logged("server", "\"leave\""))
    expect_false(page$evaluate(ticked("server", 1L)))
    page$click_now("#srv_show")
    page$wait_until(logged("server", "by = \"host\""))
    page$wait_until(ticked("server", 0L))
    page$click_now("#srv_hide")
    page$wait_until(ticked("server", 1L))
  })

  it("shows the checklist one step at a time, with keys", {
    page$scroll_to("#pins")
    # The letter keys act while the focus is on the page, not on a control or a tip.
    page$blur()
    page$press("c", wait = 0)
    page$wait_until("document.documentElement.classList.contains('checklist-on')")
    # The class is set at once; the leader line is drawn a frame later, so wait for it.
    page$wait_until("!document.getElementById('ck-leader').hasAttribute('hidden')")
    expect_true(page$evaluate("!!document.querySelector('#pins .ck-target')"))
    before <- page$evaluate("document.querySelector('#pins .tests > li.ck-current').dataset.i")
    page$press("n", wait = 0)
    page$wait_until(sprintf(
      "document.querySelector('#pins .tests > li.ck-current').dataset.i !== %s",
      js_value(before)
    ))
    page$press("c", wait = 0)
    page$wait_until("!document.documentElement.classList.contains('checklist-on')")
  })

  it("opens only the part being read in the index, and a click on a part's title goes to its first section", {
    open_parts <- "[...document.querySelectorAll('#toc .part.is-open .part-t .pn')].map((n) => n.textContent).join()"
    page$scroll_to("#pins")
    page$wait_until(sprintf("%s === '3'", open_parts))
    expect_false(page$evaluate("!!document.querySelector('#toc a[data-plate=\"start\"]').offsetParent"))
    page$click_now("#toc .part:nth-child(6) .part-t")
    page$wait_until(sprintf("%s === '6'", open_parts))
    page$wait_until("Math.abs(document.getElementById('tables').getBoundingClientRect().top) < 60")
  })

  it("fits a phone: no sideways scroll, the margin opens as a drawer and Escape closes it", {
    page$resize(375, 812)
    page$wait_until("document.documentElement.scrollWidth <= 375")
    expect_lte(page$evaluate("document.documentElement.scrollWidth"), 375L)
    page$click_now("#pull")
    expect_true(page$evaluate("document.documentElement.classList.contains('drawer-open')"))
    page$press("Escape", wait = 0)
    page$wait_until("!document.documentElement.classList.contains('drawer-open')")
    expect_identical(page$evaluate("document.activeElement.id"), "pull")
    # Focus that leaves the drawer closes it too.
    page$click_now("#pull")
    expect_true(page$evaluate("document.documentElement.classList.contains('drawer-open')"))
    page$focus(".plate.is-current .specimen [tabindex]")
    expect_false(page$evaluate("document.documentElement.classList.contains('drawer-open')"))
    page$resize(1440, 900)
    expect_identical(page$problems(), character())
  })

  it("opens at the section its address names, once the server has drawn the figures above it", {
    page$evaluate("location.search = '?section=table_pins'")
    page$wait_until("location.search === '?section=table_pins'")
    page$wait_until("!!window.Shiny?.shinyapp?.isConnected()")
    # The figures above the section land one by one; the book keeps the section aligned until the reader moves. Wait
    # for the page to land there and go quiet, not for a fixed time.
    landed <- paste(
      "Math.abs(document.getElementById('table_pins').getBoundingClientRect().top) < 60 &&",
      "document.querySelector('#toc a[aria-current=\"true\"]')?.dataset.plate === 'table_pins'"
    )
    page$wait_until(landed)
    page$settle()
    page$wait_until(landed)
    expect_lt(abs(page$rect("#table_pins")$top), 60)
    expect_identical(
      page$evaluate("document.querySelector('#toc a[aria-current=\"true\"]').dataset.plate"),
      "table_pins"
    )
  })
})

# The five sections added for the 0.1.0 API, in a book of their own: the last test reloads the page with a page-wide
# setting, which the tests above must not see.
describe("hovercraft book's newer sections in a browser", {
  page <- local_app(function() hovercraft_book(run = FALSE))
  page$resize(1440, 900)
  shown <- sprintf("document.querySelector('.%s:not([hidden])')", engine_names()$css)
  # The More control is drawn beside the tip's box, not in it: its words are the button's text.
  control <- "document.querySelector('.hc-more-strip:not([hidden]) .hc-more-strip-button')"
  says <- function(words) sprintf("(%s?.textContent ?? '').includes(%s)", control, js_value(words))
  value <- function(name) sprintf("window.Shiny.shinyapp.$inputValues[%s]", js_value(name))
  ready <- paste(
    "!!window.Shiny?.shinyapp?.isConnected() &&",
    "[...document.querySelectorAll('[data-code]')].every((p) => p.dataset.raw)"
  )
  page$wait_until(ready)

  it("opens a table row's tip from the server, and closes it again (Table tips from the server)", {
    page$scroll_to("#table_server")
    page$wait_for("#table_server tbody tr")
    page$click_now("#tsrv_show")
    page$wait_until(logged("table_server", "input$branch_tips_hint"))
    page$wait_until(ticked("table_server", 0L))
    page$wait_open()
    page$click_now("#tsrv_hide")
    page$wait_until(ticked("table_server", 1L))
    page$wait_closed()
  })

  it("draws a row's pinned tip as a card under the row, which a click away leaves open (A pinned tip ...)", {
    page$scroll_to("#in_place")
    row <- "#in_place tbody tr"
    page$wait_for(row)
    page$focus(row)
    page$press("p", wait = 0)
    card <- sprintf(
      "document.querySelector(%s)?.nextElementSibling?.hasAttribute('data-hc-panel') === true",
      js_value(row)
    )
    page$wait_until(card)
    page$wait_until(logged("in_place", "input$queue_cards_pin"))
    page$wait_until(ticked("in_place", 0L))
    page$mouse(5, 5)
    page$click(".colophon", opens = FALSE)
    # The engine's close delay: a card that a click away closed would be gone by now.
    page$hold(0.4)
    expect_true(page$evaluate(card))
    page$press("Escape", wait = 0)
    page$wait_count("[data-hc-panel]", 0)
  })

  it("grows a tip in place with More, says Less, and takes the words chosen (The More button)", {
    page$scroll_to("#more_button")
    page$focus(tip("more_button_open"))
    page$wait_open()
    page$wait_until(says("More"))
    page$press("m", wait = 0)
    page$wait_until(sprintf("%s?.textContent.includes('How it is counted')", shown))
    page$wait_until(says("Less"))
    page$press("Escape", wait = 0)
    page$blur()
    page$wait_closed()
    page$click_now("#more_button_label input:not(:checked)")
    page$wait_until(sprintf(
      "document.querySelector('[data-code=\"more_button\"]').dataset.raw.includes(%s)",
      js_value("label =")
    ))
    page$focus(tip("more_button_open"))
    page$wait_until(says("Show all"))
    page$press("Escape", wait = 0)
    page$blur()
    page$wait_closed()
  })

  it("gives one tag's tip its own words, and the tag next to it keeps the page's (The tip's built-in words)", {
    page$scroll_to("#words")
    page$click_now("#words_words input[value=english]")
    page$wait_until(sprintf(
      "document.querySelector('[data-code=\"words\"]').dataset.raw.includes(%s)",
      js_value("Dismiss")
    ))
    page$wait_for(tip("words_wait_min"))
    page$focus(tip("words_wait_min"))
    page$press("p", wait = 0)
    page$wait_until(logged("words", "input$words_wait_min_pin"))
    # The close button says its word to a screen reader, as its name.
    page$wait_until(sprintf(
      "[...%s?.querySelectorAll('button') ?? []].some((b) => b.getAttribute('aria-label') === 'Dismiss')",
      shown
    ))
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$blur()
    page$focus(tip("words_region"))
    page$wait_open()
    page$wait_until(says("More"))
    page$blur()
  })

  it("reloads the book with max_pins = 3, at the same section, and keeps two pins open (Several pinned tips)", {
    page$scroll_to("#pin_limits")
    page$click_now("#pin_limits_pins input[value=\"3\"]")
    page$wait_until(
      "location.search.includes('max_pins=3') && location.search.includes('section=pin_limits')"
    )
    page$wait_until(ready)
    expect_true(page$evaluate("document.querySelector('#pin_limits_pins input[value=\"3\"]').checked"))
    for (id in c("pin_limits_visit_date", "pin_limits_region")) {
      page$wait_for(tip(id))
      page$focus(tip(id))
      page$press("p", wait = 0)
      page$wait_until(sprintf("%s === true", value(paste0(id, "_pinned"))))
    }
    # With room for three, pinning the second leaves the first pinned.
    expect_true(page$evaluate(sprintf("%s === true", value("pin_limits_visit_date_pinned"))))
    expect_identical(page$problems(), character())
  })
})
