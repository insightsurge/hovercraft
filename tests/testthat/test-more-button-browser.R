skip_if_no_browser()

# tip_more(): the long form behind a "More" button (the default), on a tag, with the M key, in a pinned tip, and in a DT
# and a reactable table. The tip keeps its place when it grows and shrinks because the engine does (0.58.0): these tests
# prove the three behaviours the button depends on (it stays on its side and at its edge, it grows away from the item,
# and Less does not close it), and that a fresh open still picks the side that has room.
describe("the More button on a tag", {
  long_words <- paste(
    "**How it is counted.** Tickets opened Monday to Sunday, UTC. The clock runs in business hours only.",
    "Auto-closed spam is left out. A reply from a bot does not stop the clock; a reply from a person does.",
    "The figures are refreshed every hour from the helpdesk export, and a ticket that is reopened starts a new clock.",
    "Weekends and public holidays of the desk's own country are not counted, and neither are the hours when no agent",
    "is on duty. Median, not mean, so one very old ticket does not move it."
  )
  page <- local_app(
    function(long_words) {
      place <- function(x, style) htmltools::div(style = paste("position: absolute;", style), x)
      ui <- bslib::page_fluid(
        htmltools::tags$style("body { min-height: 700px; }"),
        place(
          tip_on(
            shiny::actionButton("go", "Go"),
            "Short **tip**",
            more = long_words,
            id = "go_tip",
            events = "hint",
            placement = "bottom"
          ),
          "top: 60px; left: 60px;"
        ),
        place(
          tip_on(
            shiny::actionButton("mid", "Middle"),
            "Short middle tip",
            more = long_words,
            placement = "bottom"
          ),
          "top: 470px; left: 60px;"
        ),
        place(
          tip_on(
            shiny::actionButton("edge", "Edge"),
            "Short edge tip",
            more = "A second line of words for the edge.",
            placement = "bottom"
          ),
          "top: 655px; left: 360px;"
        ),
        place(
          tip_on(
            shiny::textInput("txt", NULL, placeholder = "type here"),
            "Short text tip",
            more = "Long words for the field.",
            id = "txt_tip"
          ),
          "top: 60px; left: 300px;"
        ),
        place(
          tip_on(
            shiny::actionButton("pn", "Pin me"),
            "Short pinned tip",
            more = "The long form of the pinned tip.",
            id = "pn_tip",
            pin = TRUE,
            events = c("hint", "pin")
          ),
          "top: 60px; left: 560px;"
        ),
        place(
          tip_on(
            shiny::actionButton("lb", "Labels"),
            "Short labelled tip",
            more = tip_more("Long labelled words.", label = c(more = "Show all", less = "Show less")),
            placement = "bottom"
          ),
          "top: 160px; left: 60px;"
        ),
        place(
          tip_on(
            shiny::actionButton("pb", "Pin B"),
            "Short second pinned tip",
            more = "The long form of the second pin.",
            id = "pb_tip",
            pin = TRUE
          ),
          "top: 260px; left: 560px;"
        ),
        place(shiny::uiOutput("dyn"), "top: 260px; left: 300px;"),
        place(
          tip_on(shiny::checkboxInput("ck", "Check"), "Short check tip", more = "Long check words."),
          "top: 360px; left: 300px;"
        ),
        place(
          tip_on(
            shiny::actionButton("po", "Output"),
            "Short output tip",
            more = tip_template(tip_text("Above the output."), tip_output(shiny::textOutput("more_txt"))),
            id = "po_tip",
            pin = TRUE
          ),
          "top: 360px; left: 60px;"
        ),
        place(
          tip_on(
            shiny::actionButton("hv", "Hover"),
            "Short hover tip",
            more = tip_more("Long hover words.", on = "hover"),
            placement = "bottom"
          ),
          "top: 160px; left: 300px;"
        ),
        shiny::verbatimTextOutput("seen")
      )
      server <- function(input, output, session) {
        output$dyn <- shiny::renderUI({
          if (isTRUE(input$hide)) {
            return(NULL)
          }
          tip_on(shiny::actionButton("dy", "Dynamic"), "Short dynamic tip", more = "Long dynamic words.", id = "dy_tip")
        })
        output$more_txt <- shiny::renderText("Hello from the output")
        output$seen <- seen_inputs(input, "_(pin|hint)$")
      }
      shiny::shinyApp(ui, server)
    },
    long_words = long_words
  )
  strip_button <- ".hc-more-strip-button"
  box_of <- function(selector = hint_css()) {
    page$read(sprintf(
      "(() => { const t = document.querySelector(%s); if (!t) return null; const r = t.getBoundingClientRect(); return ({ side: t.dataset.side, top: r.top, bottom: r.bottom, left: r.left, right: r.right, height: r.height, text: t.textContent }); })()",
      js_value(selector)
    ))
  }
  # The JavaScript that says the tip `selector` names (the hint by default) has, or has not, these words in it.
  has_words <- function(words, has = TRUE, selector = hint_css()) {
    sprintf(
      "document.querySelector(%s)?.textContent.includes(%s) === %s",
      js_value(selector),
      js_value(words),
      tolower(has)
    )
  }
  wait_words <- function(words, has = TRUE, selector = hint_css()) page$wait_until(has_words(words, has, selector))
  # The JavaScript that says the button's `aria-expanded` is true (the long form is open) or false.
  is_expanded <- function(open = TRUE) {
    sprintf("document.querySelector('%s').getAttribute('aria-expanded') === '%s'", strip_button, tolower(open))
  }
  button_text <- function() page$text(strip_button)
  expanded <- function() {
    page$attr(strip_button, "aria-expanded")
  }
  wait_hint <- function(selector) {
    page$hover(selector)
    page$wait_for(strip_button)
  }

  it("starts, and a tip with a long form announces the M key and keeps the long form out of the page's tip", {
    page$wait_for("#go")
    expect_identical(
      page$evaluate("document.getElementById('go').closest('[aria-keyshortcuts]')?.getAttribute('aria-keyshortcuts')"),
      "M"
    )
    expect_identical(
      page$evaluate(with_attrs("document.getElementById('go').closest('[<attr:more>]') === null")),
      TRUE
    )
  })

  it("shows the short tip with a More button, with the pointer still, and the long form on a press", {
    wait_hint("#go")
    short <- box_of()
    expect_match(short$text, "Short tip")
    expect_no_match(short$text, "business hours")
    expect_identical(button_text(), "More")
    expect_identical(expanded(), "false")
    expect_identical(short$side, "below")
    # From here on, count the hint events the page hears: a tip that grows or shrinks sends none.
    page$evaluate(sprintf(
      "window.hints = 0; document.addEventListener('%s', () => { window.hints += 1; }); 0",
      engine_contract()$events$hint$name
    ))
    page$press_more(until = has_words("business hours"))
    long <- box_of()
    expect_match(long$text, "business hours")
    expect_identical(button_text(), "Less")
    expect_identical(expanded(), "true")
    # The tip is the same one, still open after the pointer has rested for a while, on its side, at its edge, and it grew
    # away from the item (down, as it is below).
    page$hold(1) # the tip must still be open after the pointer has rested: no signal for that
    after <- box_of()
    expect_false(is.null(after))
    expect_identical(after$side, "below")
    # Positions are pixels, kept to within 1 px (`expect_equal(tolerance = 1)` compares by relative difference, so it
    # would pass for almost any pair).
    expect_lte(abs(after$top - short$top), 1)
    expect_gt(after$bottom, short$bottom + 20)
    expect_lte(abs(after$left - short$left), 1)
    # The hint's own input said it was shown once, and the growth sent nothing.
    expect_identical(page$reported("go_tip_hint")$state, "shown")
    expect_identical(page$evaluate("window.hints"), 0L)
    expect_identical(page$problems(), character())
  })

  it("closes the long form with Less, and the tip stays open, short, on its side", {
    before <- box_of()
    page$press_more(until = has_words("business hours", FALSE))
    page$settle()
    after <- box_of()
    expect_false(is.null(after))
    expect_identical(button_text(), "More")
    expect_identical(expanded(), "false")
    expect_no_match(after$text, "business hours")
    expect_lt(after$height, before$height - 20)
    expect_identical(after$side, "below")
    expect_lte(abs(after$top - before$top), 1)
    expect_identical(page$reported("go_tip_hint")$state, "shown")
    expect_identical(page$evaluate("window.hints"), 0L)
  })

  it("starts short the next time it opens", {
    page$press_more(until = has_words("business hours"))
    expect_match(box_of()$text, "business hours")
    page$reset()
    page$wait_closed()
    wait_hint("#go")
    expect_no_match(box_of()$text, "business hours")
    expect_identical(button_text(), "More")
    page$reset()
  })

  it("stays on its side when the long form does not fit there, and the tip stays open", {
    # The item is low in the page: the short tip fits below, the long form does not.
    wait_hint("#mid")
    short <- box_of()
    expect_identical(short$side, "below")
    page$press_more(until = has_words("business hours"))
    page$settle()
    long <- box_of()
    expect_false(is.null(long))
    expect_match(long$text, "business hours")
    expect_identical(long$side, "below")
    expect_lte(abs(long$top - short$top), 1)
    expect_lte(long$bottom, 700 + 1)
    # It is capped to the room it has, and scrolls, instead of flipping to the other side.
    expect_identical(
      page$evaluate(sprintf("(document.querySelector('%s').dataset.cap ?? '') === 'true'", hint_css())),
      TRUE
    )
    # It scrolls instead of flipping to the other side.
    page$press_more(until = has_words("business hours", FALSE))
    page$settle()
    expect_identical(box_of()$side, "below")
    expect_no_match(box_of()$text, "business hours")
    page$reset()
  })

  it("still picks the side that has room on a fresh open, near the bottom of the page", {
    wait_hint("#edge")
    fresh <- box_of()
    expect_identical(fresh$side, "above")
    page$press_more(until = has_words("second line of words"))
    page$settle()
    grown <- box_of()
    expect_identical(grown$side, "above")
    # Grown away from the item: the edge that faces it did not move.
    expect_lte(abs(grown$bottom - fresh$bottom), 1)
    expect_lt(grown$top, fresh$top)
    page$reset()
  })

  it("opens and closes the long form with the M key while the focus is on the item", {
    page$focus("#go")
    page$wait_for(hint_css())
    # The key is taken: nothing else on the page acts on it too (a table's own keys, a browser's quick find).
    page$evaluate(
      "window.addEventListener('keydown', (e) => { window.__taken = e.defaultPrevented; }, { once: true }); 0"
    )
    page$press("m", wait = 0)
    wait_words("business hours")
    expect_true(page$evaluate("window.__taken"))
    expect_identical(button_text(), "Less")
    page$press("m", wait = 0)
    wait_words("business hours", has = FALSE)
    expect_identical(button_text(), "More")
    expect_identical(page$evaluate("document.activeElement.id"), "go")
    page$reset()
  })

  it("keeps the long form and its button when a pinned item is drawn again", {
    # What a renderUI() sends: the same item on a new element, with nothing of the page's state on it.
    page$evaluate("window.__again = document.getElementById('pb').cloneNode(true); 0")
    page$pin_key("#pb")
    page$wait_pinned()
    page$press("m", wait = 0)
    wait_words("The long form of the second pin.", selector = pin_css())
    page$evaluate("document.getElementById('pb').replaceWith(window.__again); 0")
    page$hold(0.6) # the pin must not close or go back to its short form
    wait_words("The long form of the second pin.", selector = pin_css())
    expect_identical(
      page$evaluate(
        "[...document.querySelectorAll('.hc-more-strip button')].filter((b) => b.getClientRects().length).map((b) => b.textContent).join()"
      ),
      "Less"
    )
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$reset()
  })

  it("draws the button above a tip inside a native dialog, which the browser keeps on top", {
    page$evaluate(
      "const d = document.createElement('dialog'); d.id = 'dlg'; d.style.cssText = 'width: 500px; height: 300px';
      d.append(document.getElementById('lb').cloneNode(true)); d.firstChild.id = 'in_dlg'; document.body.append(d); d.showModal(); 0"
    )
    page$hover("#in_dlg")
    page$wait_until(
      "(() => { const b = document.querySelector('.hc-more-strip-hint button'); if (!b) return false; const r = b.getBoundingClientRect(); return b.contains(document.elementFromPoint(r.x + r.width / 2, r.y + r.height / 2)); })()"
    )
    page$evaluate("document.getElementById('dlg').close(); document.getElementById('dlg').remove(); 0")
    page$reset()
  })

  it("opens and closes the long form with the M key while the pointer hovers the item", {
    wait_hint("#go")
    expect_false(isTRUE(grepl("business hours", box_of()$text)))
    page$press("m", wait = 0)
    wait_words("business hours")
    expect_identical(button_text(), "Less")
    page$press("m", wait = 0)
    wait_words("business hours", has = FALSE)
    expect_identical(button_text(), "More")
    page$reset()
  })

  it("opens the long form with the M key while the pointer rests on the open hint and not on the item", {
    wait_hint("#go")
    at <- page$centre(hint_css())
    page$mouse(at[[1]], at[[2]])
    page$wait_until(sprintf(
      "document.querySelector('%s').matches(':hover') && !document.getElementById('go').matches(':hover')",
      hint_css()
    ))
    page$press("m", wait = 0)
    wait_words("business hours")
    expect_identical(button_text(), "Less")
    page$reset()
  })

  it("acts on the item whose hint is on show when the focus is on another, and does nothing from a field", {
    page$focus("#mid")
    wait_hint("#go")
    page$press("m", wait = 0)
    wait_words("business hours")
    page$reset()
    page$focus("#txt")
    wait_hint("#go")
    prevented <- page$evaluate(
      "(() => { const e = new KeyboardEvent('keydown', { key: 'm', bubbles: true, cancelable: true }); document.activeElement.dispatchEvent(e); return e.defaultPrevented; })()"
    )
    expect_false(prevented)
    page$hold(0.4) # the key must not toggle anything: nothing happening has no signal
    expect_no_match(box_of()$text, "business hours")
    page$reset()
  })

  it("does not take the M key inside a text field, where a letter is a letter", {
    page$focus("#txt")
    page$wait_for(hint_css())
    # A key that the layer took would be prevented: in a field the letter goes through to the field.
    prevented <- page$evaluate(
      "(() => { const e = new KeyboardEvent('keydown', { key: 'm', bubbles: true, cancelable: true }); document.activeElement.dispatchEvent(e); return e.defaultPrevented; })()"
    )
    expect_false(prevented)
    page$hold(0.4) # the key must not toggle anything: nothing happening has no signal
    expect_no_match(box_of()$text, "Long words for the field")
    page$reset()
  })

  it("takes the M key on a check box, which takes no letters, and holds it down toggles once", {
    page$focus("#ck")
    page$wait_for(hint_css())
    page$press("m", wait = 0)
    wait_words("Long check words")
    # A key held down sends repeats: they do not toggle again.
    page$evaluate(
      "document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'm', repeat: true, bubbles: true, cancelable: true })); 0"
    )
    page$hold(0.6) # a repeat must not toggle again: nothing happening has no signal
    expect_match(box_of()$text, "Long check words")
    page$reset()
  })

  it("says the buttons' own words", {
    wait_hint("#lb")
    expect_identical(button_text(), "Show all")
    page$press_more(until = is_expanded())
    expect_identical(button_text(), "Show less")
    page$reset()
  })

  it("gives a pinned tip the buttons too, and says 'updated' when it grows", {
    page$focus("#pn")
    page$press("p", wait = 0)
    page$wait_pinned()
    page$wait_for(strip_button)
    expect_identical(page$reported("pn_tip_pin")$state, "pinned")
    expect_no_match(box_of(pin_css())$text, "long form of the pinned")
    expect_identical(button_text(), "More")
    page$press_more()
    page$wait_text(pin_css(), "long form of the pinned")
    page$wait_reported("pn_tip_pin", "v.state === 'updated'")
    expect_identical(button_text(), "Less")
    # The pin is still there, drawn again, not closed.
    expect_false(is.null(box_of(pin_css())))
    page$press_more()
    page$wait_until(sprintf(
      "!document.querySelector('%s').textContent.includes('long form of the pinned')",
      pin_css()
    ))
    expect_false(is.null(box_of(pin_css())))
    page$press("Escape", wait = 0)
    page$wait_reported("pn_tip_pin", "v.state === 'closed'")
    expect_identical(page$problems(), character())
  })

  it("opens the long form of a pinned tip with the M key, from the item and from inside the tip", {
    page$focus("#pn")
    page$press("p", wait = 0)
    page$wait_pinned()
    page$wait_for(strip_button)
    has_long <- function() box_of(pin_css())$text |> grepl("long form of the pinned", x = _, fixed = TRUE)
    wait_long_pinned <- function(has = TRUE) wait_words("long form of the pinned", has, pin_css())
    expect_false(has_long())
    page$press("m", wait = 0)
    wait_long_pinned()
    page$press("m", wait = 0)
    wait_long_pinned(FALSE)
    # The reader tabs into the pinned tip: the key works from there too.
    page$focus(pin_css())
    expect_identical(
      page$evaluate(sprintf("document.querySelector('%s').contains(document.activeElement)", pin_css())),
      TRUE
    )
    page$press("m", wait = 0)
    wait_long_pinned()
    page$press("m", wait = 0)
    wait_long_pinned(FALSE)
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("keeps a pinned tip's button and its M key when a hint opens somewhere else", {
    page$focus("#pb")
    page$press("p", wait = 0)
    page$wait_pinned()
    pinned_buttons <- function() page$count(strip_button)
    expect_identical(pinned_buttons(), 1L)
    # A hint opens on another item: the pinned tip keeps its button, and the hint has its own.
    wait_hint("#go")
    page$wait_count(strip_button, 2)
    page$focus("#pb")
    page$press("m", wait = 0)
    wait_words("long form of the second pin", selector = pin_css())
    page$press("m", wait = 0)
    wait_words("long form of the second pin", has = FALSE, selector = pin_css())
    # The hint of "go" and the pin are both open: each Escape closes one of them.
    page$press("Escape", wait = 0)
    page$settle(0.1)
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$reset()
    expect_identical(pinned_buttons(), 0L)
  })

  it("makes the pinned tip's button a tab stop after the tip's own, and the buttons say their state", {
    page$focus("#pn")
    page$press("p", wait = 0)
    page$wait_for(strip_button)
    last_stop <- sprintf(
      "(() => { const l = [...document.querySelector('%s').querySelectorAll('button, a[href]')]; return l[l.length - 1]; })()",
      pin_css()
    )
    page$evaluate(sprintf("%s.focus()", last_stop))
    page$press("Tab", wait = 0)
    page$wait_until(sprintf("document.activeElement === document.querySelector('%s')", strip_button))
    # A key press on a button is a click: the test sends the click a keyboard would.
    page$evaluate("document.activeElement.click(); 0")
    page$wait_attr(strip_button, "aria-expanded", "true")
    expect_identical(expanded(), "true")
    page$wait_text(pin_css(), "long form of the pinned")
    # Focus is still on the button, which says Less now; Shift+Tab goes back into the tip.
    expect_identical(
      page$evaluate(sprintf("document.activeElement === document.querySelector('%s')", strip_button)),
      TRUE
    )
    expect_identical(button_text(), "Less")
    page$evaluate(
      "document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'Tab', shiftKey: true, bubbles: true, cancelable: true })); 0"
    )
    page$settle()
    expect_identical(
      page$evaluate(sprintf("document.querySelector('%s').contains(document.activeElement)", pin_css())),
      TRUE
    )
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("starts the long form of a pinned tip with a hairline, and takes it away with Less", {
    page$focus("#pn")
    page$press("p", wait = 0)
    page$wait_for(strip_button)
    hairlines <- function() page$count(sprintf("%s .hc-long-first", pin_css()))
    expect_identical(hairlines(), 0L)
    page$press_more()
    page$wait_count(sprintf("%s .hc-long-first", pin_css()), 1)
    page$press_more()
    page$wait_count(sprintf("%s .hc-long-first", pin_css()), 0)
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("says only the long form to a screen reader, and clears it when the tip goes", {
    live <- function() page$evaluate("document.querySelector('.hc-more-strip-live')?.textContent ?? ''")
    # "Short middle tip" would show if the short form were read again; the long words hold "Unless" nowhere, so the check
    # is on what is said.
    wait_hint("#go")
    page$press_more()
    page$wait_until(
      "(document.querySelector('.hc-more-strip-live')?.textContent ?? '').includes('business hours')"
    )
    expect_no_match(live(), "Short tip", fixed = TRUE)
    page$press_more()
    page$wait_text(".hc-more-strip-live", is = "Less")
    page$press_more()
    page$reset()
    page$wait_until("(document.querySelector('.hc-more-strip-live')?.textContent ?? '') === ''")
  })

  it("removes the button when a renderUI() draws the item again, with no error", {
    wait_hint("#dy")
    page$press_more(until = has_words("Long dynamic words"))
    expect_match(box_of()$text, "Long dynamic words")
    page$evaluate("Shiny.setInputValue('hide', true, { priority: 'event' })")
    page$wait_gone("#dy")
    # The item below may have moved under the pointer, and its own tip has a button: only one with no item may not stay.
    page$mouse(1, 1)
    page$wait_gone(strip_button)
    expect_identical(page$problems(), character())
  })

  it("shows a Shiny output that the long form of a pinned tip holds", {
    page$focus("#po")
    page$press("p", wait = 0)
    page$wait_for(strip_button)
    page$press_more()
    page$wait_text(pin_css(), "Hello from the output")
    page$press_more()
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    expect_identical(page$problems(), character())
  })
})

describe("the More button in a DT and a reactable table", {
  skip_if_not_installed("DT")
  skip_if_not_installed("reactable")
  scores <- team_scores(2, detail = c("Won last four games away", "Strong home record"))
  page <- local_app(
    function(scores) {
      ui <- bslib::page_fluid(
        htmltools::div(style = "padding: 40px 24px;", DT::DTOutput("dt")),
        htmltools::div(style = "padding: 40px 24px;", reactable::reactableOutput("rt"))
      )
      tipped <- function(widget, id) {
        tip_table(
          widget,
          cells = list(team = tip_spec("**{{ team }}**", more = "Detail: {{ detail }}")),
          headers = list(wins = tip_spec("Games won", more = "Counted from the first match.")),
          id = id
        )
      }
      server <- function(input, output, session) {
        output$dt <- DT::renderDT(tipped(DT::datatable(scores, rownames = FALSE, options = list(dom = "t")), "tdt"))
        output$rt <- reactable::renderReactable(tipped(reactable::reactable(scores), "trt"))
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  strip_button <- ".hc-more-strip-button"
  text <- function() page$evaluate(sprintf("document.querySelector('%s')?.textContent ?? ''", hint_css()))

  it("starts and draws the tables with the long form held, not shown", {
    page$wait_count("#dt tbody td[<attr:id>]", 2)
    page$wait_count("#rt [role=cell][<attr:id>]", 2)
    expect_identical(page$count("[<attr:more_on>]"), 0L)
    expect_identical(page$attr("#dt tbody td", "aria-keyshortcuts"), "M")
  })

  for (case in list(
    list(name = "a DT cell", cell = "#dt tbody tr:first-child td:first-child", long = "Won last four games away"),
    list(name = "a reactable cell", cell = "#rt [role=cell]:first-child", long = "Won last four games away"),
    list(name = "a DT header cell", cell = "#dt thead th:nth-child(2)", long = "Counted from the first match"),
    list(
      name = "a reactable header cell",
      cell = "#rt [role=columnheader]:nth-child(2)",
      long = "Counted from the first match"
    )
  )) {
    local({
      case <- case
      it(paste("opens the long form of", case$name, "with More and shrinks it with Less, the tip staying open"), {
        page$mouse(5, 5, FALSE)
        page$wait_closed()
        page$hover(case$cell)
        page$wait_for(strip_button)
        expect_no_match(text(), case$long, fixed = TRUE)
        at <- page$centre(strip_button)
        page$mouse(at[[1]], at[[2]], click = TRUE)
        page$wait_text(hint_css(), case$long)
        page$settle()
        expect_match(text(), case$long, fixed = TRUE)
        at <- page$centre(strip_button)
        page$mouse(at[[1]], at[[2]], click = TRUE)
        page$wait_until(sprintf(
          "!document.querySelector('%s')?.textContent.includes('%s')",
          hint_css(),
          case$long
        ))
        page$settle()
        expect_false(identical(text(), ""))
        page$mouse(5, 5, FALSE)
        page$wait_closed()
      })
    })
  }

  it("opens and closes the long form of a table cell with the M key, beside the table's own arrow keys", {
    page$mouse(5, 5, FALSE)
    page$wait_closed()
    page$focus("#dt tbody tr:first-child td:first-child")
    page$wait_for(hint_css())
    long_js <- sprintf("document.querySelector('%s')?.textContent.includes('Won last four games away')", hint_css())
    page$press("m", wait = 0)
    page$wait_until(long_js)
    page$press("m", wait = 0)
    page$wait_until(paste0("!", long_js))
    # The arrow keys still move between the cells that have a tip.
    page$press("ArrowDown", wait = 0)
    page$wait_until(
      "document.activeElement === document.querySelector('#dt tbody tr:nth-child(2) td:first-child')"
    )
    page$blur()
  })
})

# A page whose only long form arrives with renderUI(): the More layer and its settings reach the page with the output,
# after the page has loaded, and the button must still be drawn. The page above also has static long forms, which load
# the layer with the page, so it can't tell.
describe("the More button on a page whose only long form comes from renderUI()", {
  page <- local_app(function() {
    ui <- bslib::page_fluid(use_hovercraft(), shiny::uiOutput("dyn"))
    server <- function(input, output, session) {
      output$dyn <- shiny::renderUI(
        tip_on(shiny::actionButton("dy", "Dynamic"), "Short words.", more = "Long dynamic words.", id = "dy_tip")
      )
    }
    shiny::shinyApp(ui, server)
  })
  strip_button <- ".hc-more-strip:not([hidden]) .hc-more-strip-button"

  it("draws the More button, and the button opens the long form", {
    page$wait_for("#dy")
    page$hover("#dy")
    page$wait_text(strip_button, is = "More")
    page$click_now(strip_button)
    page$wait_until(sprintf(
      "(document.querySelector('.%s:not([hidden])')?.textContent ?? '').includes('Long dynamic words.')",
      engine_names()$css
    ))
    page$wait_text(strip_button, is = "Less")
    expect_identical(page$problems(), character())
  })
})

describe("the More button as its tip closes", {
  path <- page_file(
    use_hovercraft(style = tip_style(motion = "slide")),
    place(tip_on(htmltools::tags$button(id = "go", "Run"), "Short", more = "Long words."), "left: 40px; top: 40px;")
  )
  # Real time: what goes first, the tip or its button, is a matter of a few frames, and the page's faster clock puts both
  # into one.
  page <- local_page(path, real_time = TRUE)

  it("leaves with the tip's exit, not before it", {
    page$hover("#go")
    page$wait_for(".hc-more-strip-button")
    page$evaluate(sprintf(
      paste0(
        "window.__gone = null; const box = document.querySelector('.%s:not([hidden])');",
        " new MutationObserver(() => { const b = document.querySelector('.hc-more-strip-button');",
        " if (window.__gone === null && (!b || !b.checkVisibility())) window.__gone = box.hasAttribute('data-leaving'); })",
        ".observe(document.body, { subtree: true, childList: true, attributes: true }); 0"
      ),
      engine_names()$css
    ))
    page$press("Escape", wait = 0)
    page$wait_until("window.__gone !== null")
    expect_false(as.logical(page$evaluate("window.__gone")))
  })
})
