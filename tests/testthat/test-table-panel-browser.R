skip_if_no_browser(c("DT", "reactable"))

# tip_spec(to = "in_place") in real DT (client and server mode) and reactable tables: a row's pinned tip is drawn as a panel
# under its row, follows its row through a sort, closes with it when the row leaves the page, leaves the widget's own
# inputs alone, shares the pin limit, and has its own Escape. The pins are made by the pin key with the focus on the row.
describe("a row's pinned tip drawn in place", {
  scores <- team_scores(6)
  page <- local_app(
    function(scores) {
      row <- function() {
        tip_spec(
          "**{{ team }}**: {{ wins | number:0 }} wins",
          more = tip_more(
            tip_template(tip_text("The long form of {{ team }}."), tip_output("live")),
            on = "button"
          ),
          pin = TRUE,
          events = "pin",
          to = "in_place"
        )
      }
      tipped <- function(widget, id, max_pins = NULL) tip_table(widget, rows = row(), id = id, max_pins = max_pins)
      ui <- bslib::page_fluid(
        use_hovercraft(max_pins = 3),
        shiny::actionButton("rerender", "Draw again"),
        tip_on(shiny::actionButton("fl", "Float", tabindex = "0"), "A floating pin", id = "fl_tip", pin = TRUE),
        shiny::actionButton("fresh", "New data"),
        shiny::actionButton("replace", "Replace data"),
        DT::DTOutput("dtp"),
        DT::DTOutput("dtc"),
        DT::DTOutput("dts"),
        DT::DTOutput("dtm"),
        DT::DTOutput("dtx"),
        reactable::reactableOutput("rt"),
        shiny::textOutput("live"),
        shiny::verbatimTextOutput("seen"),
        shiny::textOutput("rsel")
      )
      server <- function(input, output, session) {
        output$live <- shiny::renderText("Live output text")
        output$dtc <- DT::renderDT(
          {
            input$rerender
            tipped(DT::datatable(scores, rownames = FALSE, options = list(pageLength = 6)), "dtc")
          },
          server = FALSE
        )
        output$dts <- DT::renderDT({
          tipped(DT::datatable(scores, rownames = FALSE, options = list(pageLength = 3)), "dts")
        })
        proxy <- DT::dataTableProxy("dts")
        shiny::observeEvent(input$replace, DT::replaceData(proxy, scores[c(4, 5, 6), ], rownames = FALSE))
        output$dtm <- DT::renderDT(
          tipped(DT::datatable(scores, rownames = FALSE, options = list(pageLength = 6)), "dtm", max_pins = 1),
          server = FALSE
        )
        # The long form shows on the pin: a pinned tip that grows from the hint, which a panel must not do.
        output$dtp <- DT::renderDT(
          tip_table(
            DT::datatable(scores, rownames = FALSE, options = list(pageLength = 6)),
            rows = tip_spec(
              "**{{ team }}**: {{ wins | number:0 }} wins",
              more = tip_more("The long form of {{ team }}.", on = "pin"),
              pin = TRUE,
              to = "in_place"
            ),
            id = "dtp"
          ),
          server = FALSE
        )
        wide <- cbind(scores, setNames(lapply(1:10, function(i) scores$wins + i), paste0("col", 1:10)))
        output$dtx <- DT::renderDT(
          tipped(DT::datatable(wide, rownames = FALSE, options = list(scrollX = TRUE, pageLength = 3)), "dtx"),
          server = FALSE
        )
        output$rt <- reactable::renderReactable(
          tipped(reactable::reactable(scores, defaultPageSize = 3, selection = "single", onClick = "select"), "rt")
        )
        shiny::observeEvent(input$fresh, reactable::updateReactable("rt", data = scores[c(4, 5, 6, 1), ]))
        output$rsel <- shiny::renderText(paste("selected:", toString(reactable::getReactableState("rt", "selected"))))
        output$seen <- seen_inputs(input, "_(pin|pinned|rows_selected|cell_clicked|row_last_clicked)$")
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  # Pins the row by the pin key, with the focus on it, as a keyboard reader does.
  after_row <- function(selector) {
    page$evaluate(sprintf(
      "(() => { const r = document.querySelector(%s); return r?.nextElementSibling?.hasAttribute('data-hc-panel') === true; })()",
      js_value(selector)
    ))
  }
  poke <- function(id) page$evaluate(sprintf("Shiny.setInputValue('%s', Date.now(), { priority: 'event' })", id))

  it("starts, and draws the rows with a pin, the panel mark and no panel", {
    page$wait_count("#dtc tbody tr[<attr:id>]", 6)
    page$wait_count("#rt [role=row][<attr:id>]", 3)
    expect_identical(
      page$evaluate("document.querySelector('#dtc tbody tr').hasAttribute('data-hc-table-panel')"),
      TRUE
    )
    expect_identical(page$count("[data-hc-panel]"), 0L)
  })

  it("draws the pinned tip of a DT row as a panel row right under it, a region, with the row marked open", {
    page$pin_key(row_css("dtc", 3))
    page$wait_pinned()
    expect_true(after_row(row_css("dtc", 3)))
    expect_identical(page$evaluate("document.querySelector('[data-hc-panel]').tagName"), "TR")
    expect_identical(page$attr(pin_css(), "role"), "region")
    expect_identical(page$evaluate(sprintf("document.querySelector('%s').dataset.side", pin_css())), "in")
    expect_match(page$text(pin_css()), "Hares")
    expect_identical(
      page$attr(row_css("dtc", 3), "aria-expanded"),
      "true"
    )
    expect_identical(page$evaluate("document.querySelector('[data-hc-panel] td').colSpan"), 2L)
    page$wait_reported("dtc_pinned", "v.length === 1 && v[0].row === 3")
    expect_identical(page$reported("dtc_pin")$state, "pinned")
  })

  it("keeps the panel under the same data row when DT sorts, with the pin open and the inputs unchanged", {
    page$evaluate("$('#dtc table').DataTable().order([1, 'desc']).draw(); 0")
    page$wait_text("#dtc tbody td", like = "^Lynx")
    page$wait_until(sprintf(
      "document.querySelector('%s')?.nextElementSibling?.hasAttribute('data-hc-panel') === true",
      row_css("dtc", 3)
    ))
    expect_identical(page$count("[data-hc-panel]"), 1L)
    expect_identical(page$pinned(), "dtc/row/3")
    expect_match(page$text(pin_css()), "Hares")
    expect_identical(length(page$reported("dtc_pinned")), 1L)
    expect_identical(page$reported("dtc_pin")$state, "pinned")
  })

  it("changes the panel's colspan when a column is hidden and shown, and keeps the focus in the panel through a sort", {
    colspan <- function() page$evaluate("document.querySelector('[data-hc-panel] td').colSpan")
    expect_identical(colspan(), 2L)
    page$evaluate("$('#dtc table').DataTable().column(1).visible(false); 0")
    page$wait_until("document.querySelector('[data-hc-panel] td').colSpan === 1")
    page$evaluate("$('#dtc table').DataTable().column(1).visible(true); 0")
    page$wait_until("document.querySelector('[data-hc-panel] td').colSpan === 2")
    # The reader is in the panel; the table sorts; the focus is still in the panel, not on the page.
    page$focus(pin_css())
    expect_identical(
      page$evaluate("document.querySelector('[data-hc-panel]').contains(document.activeElement)"),
      TRUE
    )
    page$evaluate("$('#dtc table').DataTable().order([1, 'asc']).draw(); 0")
    page$wait_text("#dtc tbody td", like = "^Voles")
    page$wait_until(
      "document.querySelector('[data-hc-panel]')?.contains(document.activeElement) === true"
    )
    page$evaluate("$('#dtc table').DataTable().order([1, 'desc']).draw(); 0")
    page$wait_text("#dtc tbody td", like = "^Lynx")
  })

  it("leaves DT's own inputs alone for a click inside the panel, and does not close for a click away", {
    expect_null(page$reported("dtc_rows_selected"))
    page$click_now(pin_css())
    page$click_now("[data-hc-panel] td")
    page$evaluate(
      "document.querySelector('[data-hc-panel] td').dispatchEvent(new MouseEvent('dblclick', { bubbles: true })); 0"
    )
    page$settle()
    expect_null(page$reported("dtc_rows_selected"))
    # DT says `list()` for a click it has not had.
    expect_length(page$reported("dtc_cell_clicked"), 0L)
    expect_null(page$reported("dtc_row_last_clicked"))
    # A click away (on the page, outside the table) does not close a panel; it is a panel, not a floating tip.
    page$mouse(5, 5, click = TRUE)
    page$hold(0.5) # nothing must happen: the engine's own timers have run out when the panel is still there
    expect_identical(page$pinned(), "dtc/row/3")
    expect_identical(page$count("[data-hc-panel]"), 1L)
    # The pin key on the open row does nothing: no toggle.
    page$pin_key(row_css("dtc", 3))
    page$hold(0.5) # the key on a pinned row must do nothing: nothing happening has no signal
    expect_identical(page$pinned(), "dtc/row/3")
  })

  it("opens the long form with the More button inside the panel, in flow, and Escape on the button closes its own panel", {
    strip <- "[data-hc-panel] .hc-more-strip-in button"
    expect_identical(page$count(strip), 1L)
    expect_identical(
      page$evaluate(sprintf("getComputedStyle(document.querySelector('%s').parentElement).position", strip)),
      "static"
    )
    page$click_now(strip)
    page$wait_text(pin_css(), "long form of Hares")
    page$wait_text(pin_css(), "Live output text")
    expect_identical(
      page$attr(strip, "aria-expanded"),
      "true"
    )
    # The tip drew again and is still the same pin, in its panel.
    expect_identical(page$count("[data-hc-panel]"), 1L)
    page$focus(strip)
    page$press("Escape", wait = 0)
    page$wait_count("[data-hc-panel]", 0)
    expect_identical(page$pinned(), character())
    expect_identical(
      page$evaluate(sprintf("document.activeElement === document.querySelector('%s')", row_css("dtc", 3))),
      TRUE
    )
    # The row no longer says it is expanded.
    expect_null(page$attr(row_css("dtc", 3), "aria-expanded"))
  })

  it("closes the pin as gone when a filter hides the row, takes the panel away, and reopens nothing", {
    page$pin_key(row_css("dtc", 3))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    page$evaluate("$('#dtc table').DataTable().search('Voles').draw(); 0")
    page$wait_reported("dtc_pin", "v.state === 'closed'")
    expect_identical(page$reported("dtc_pin")$reason, "gone")
    page$wait_count("[data-hc-panel]", 0)
    page$evaluate("$('#dtc table').DataTable().search('').draw(); 0")
    page$hold(0.3) # nothing must reopen when the row comes back: nothing happening has no signal
    page$settle()
    expect_identical(page$count("[data-hc-panel]"), 0L)
    expect_identical(page$pinned(), character())
    expect_identical(length(page$reported("dtc_pinned")), 0L)
  })

  it("keeps a pin on its row in DT's server mode through a sort, and closes it as gone on another page", {
    page$pin_key(row_css("dts", 3))
    page$wait_reported("dts_pin", "v.state === 'pinned'")
    expect_true(after_row(row_css("dts", 3)))
    # Sorted by wins, ascending, the page shows Voles, Hares, Moles: Hares is data row 3 and has moved up one place.
    page$evaluate("$('#dts table').DataTable().order([1, 'asc']).draw(); 0")
    page$wait_text("#dts tbody td", like = "^Voles")
    page$wait_until(sprintf(
      "document.querySelector('%s')?.nextElementSibling?.hasAttribute('data-hc-panel') === true",
      row_css("dts", 3)
    ))
    expect_identical(page$count("[data-hc-panel]"), 1L)
    expect_identical(page$pinned(), "dts/row/3")
    page$evaluate("$('#dts table').DataTable().page(1).draw(false); 0")
    page$wait_reported("dts_pin", "v.state === 'closed'")
    expect_identical(page$reported("dts_pin")$reason, "gone")
    page$wait_count("[data-hc-panel]", 0)
    page$evaluate("$('#dts table').DataTable().order([0, 'asc']).page(0).draw(false); 0")
    page$wait_text("#dts tbody td", like = "^Foxes")
  })

  it("re-seats the panel in the new row when DT::replaceData() gives the table new values, with one panel", {
    page$pin_key("#dts tbody tr:nth-child(1)")
    page$wait_reported("dts_pin", "v.state === 'pinned'")
    first_id <- page$attr("#dts tbody tr:nth-child(1)", "<attr:id>")
    expect_identical(page$pinned(), first_id)
    poke("replace")
    page$wait_text("#dts", "Lynx")
    page$wait_until(sprintf(
      with_attrs(
        "document.querySelector('[<attr:id>=\"%s\"]')?.nextElementSibling?.hasAttribute('data-hc-panel') === true"
      ),
      first_id
    ))
    expect_identical(page$count("#dts [data-hc-panel]"), 1L)
    expect_identical(page$pinned(), first_id)
    page$close_all()
  })

  it("survives Shiny drawing a DT again while open: one panel, in the new row, and its output still bound", {
    page$evaluate("$('#dtc table').DataTable().order([0, 'asc']).draw(); 0")
    page$pin_key(row_css("dtc", 2))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    page$click_now("[data-hc-panel] .hc-more-strip-in button")
    page$wait_text(pin_css(), "Live output text")
    page$evaluate(sprintf("window.oldRow = document.querySelector('%s'); 0", row_css("dtc", 2)))
    poke("rerender")
    page$wait_until("window.oldRow.isConnected === false")
    page$wait_until(sprintf(
      "document.querySelector('%s')?.nextElementSibling?.hasAttribute('data-hc-panel') === true",
      row_css("dtc", 2)
    ))
    expect_identical(page$count("#dtc [data-hc-panel]"), 1L)
    expect_identical(page$pinned(), "dtc/row/2")
    # The new row keeps the long form the old one had (#232): no second press of More, and the output in it is bound
    # and shows its text.
    page$wait_text("[data-hc-panel] .hc-more-strip-in button", is = "Less")
    page$wait_text(pin_css(), "Live output text")
    expect_identical(
      page$count("[data-hc-panel] .shiny-bound-output"),
      1L
    )
    page$close_all()
  })

  it("counts an in-place pin in the table's own limit: the second pin replaces the first, and one panel is left", {
    page$pin_key(row_css("dtm", 1))
    page$wait_reported("dtm_pin", "v.state === 'pinned' && v.row === 1")
    page$pin_key(row_css("dtm", 2))
    page$wait_reported("dtm_pin", "v.state === 'pinned' && v.row === 2")
    page$wait_count("#dtm [data-hc-panel]", 1)
    expect_identical(page$pinned(), "dtm/row/2")
    expect_true(after_row(row_css("dtm", 2)))
    page$wait_reported("dtm_pinned", "v.length === 1 && v[0].row === 2")
    page$close_all()
  })

  it("gives a Shiny output to the newest of two panels, and the older one says it is shown in another tip", {
    for (n in c(1, 2)) {
      page$pin_key(row_css("dtc", n))
      page$wait_count("[data-hc-panel]", n)
      page$evaluate(sprintf(
        "document.querySelector('%s').nextElementSibling.querySelector('.hc-more-strip-in button').click(); 0",
        row_css("dtc", n)
      ))
      page$wait_until(sprintf(
        "document.querySelector('%s').nextElementSibling.textContent.includes('The long form of')",
        row_css("dtc", n)
      ))
    }
    expect_identical(page$count("[data-hc-panel]"), 2L)
    newest <- page$evaluate(sprintf("document.querySelector('%s').nextElementSibling.textContent", row_css("dtc", 2)))
    oldest <- page$evaluate(sprintf("document.querySelector('%s').nextElementSibling.textContent", row_css("dtc", 1)))
    expect_match(newest, "Live output text", fixed = TRUE)
    expect_match(oldest, "Shown in another tip", fixed = TRUE)
    # A column that is shown or hidden moves no panel and takes no output from the newest.
    page$evaluate("$('#dtc table').DataTable().column(1).visible(false); 0")
    page$settle()
    page$evaluate("$('#dtc table').DataTable().column(1).visible(true); 0")
    page$settle()
    newest <- page$evaluate(sprintf("document.querySelector('%s').nextElementSibling.textContent", row_css("dtc", 2)))
    expect_match(newest, "Live output text", fixed = TRUE)
    # Each More button is its own: the older panel's button still works, and its Escape closes its own panel only.
    page$evaluate(sprintf(
      "document.querySelector('%s').nextElementSibling.querySelector('.hc-more-strip-in button').focus(); 0",
      row_css("dtc", 1)
    ))
    page$press("Escape", wait = 0)
    page$wait_count("[data-hc-panel]", 1)
    expect_identical(page$pinned(), "dtc/row/2")
    page$close_all()
  })

  it("opens a reactable row's pinned tip as a panel in the row's group, with the roles of a table", {
    page$pin_key(row_css("rt", 2))
    page$wait_reported("rt_pin", "v.state === 'pinned'")
    expect_true(after_row(row_css("rt", 2)))
    expect_identical(
      page$evaluate(
        "document.querySelector('#rt [data-hc-panel]').parentElement.className.includes('rt-tr-group')"
      ),
      TRUE
    )
    expect_identical(page$attr("#rt [data-hc-panel]", "role"), "row")
    expect_identical(
      page$attr("#rt [data-hc-panel] > div", "role"),
      "cell"
    )
    expect_identical(
      page$attr(row_css("rt", 2), "aria-expanded"),
      "true"
    )
    expect_identical(page$attr(pin_css(), "role"), "region")
    # The widget's own selection is as it was: nothing is selected.
    expect_identical(page$text("#rsel"), "selected: ")
    # The same after a click inside the panel.
    page$click_now("#rt [data-hc-panel] .hc-tip")
    page$click_now("#rt [data-hc-panel]")
    page$hold(0.3) # the click must select nothing: nothing happening has no signal
    page$settle()
    expect_identical(page$text("#rsel"), "selected: ")
  })

  it("keeps a Shiny output bound in a reactable panel across a close and a reopen", {
    for (round in 1:2) {
      page$pin_key(row_css("rt", 1))
      page$wait_pinned()
      page$click_now("#rt [data-hc-panel] .hc-more-strip-in button")
      page$wait_text(pin_css(), "Live output text")
      page$close_all()
    }
  })

  it("closes the pin and takes the panel away when reactable shows other rows in its nodes", {
    page$evaluate(
      "[...document.querySelectorAll('#rt .rt-next-button, #rt [aria-label=\"Next page\"]')][0]?.click(); 0"
    )
    page$wait_reported("rt_pin", "v.state === 'closed'")
    expect_identical(page$reported("rt_pin")$reason, "host")
    page$wait_count("[data-hc-panel]", 0)
    expect_identical(page$pinned(), character())
    page$evaluate(
      "[...document.querySelectorAll('#rt .rt-prev-button, #rt [aria-label=\"Previous page\"]')][0]?.click(); 0"
    )
    page$wait_for(row_css("rt", 1))
  })

  it("keeps a reactable panel on the same row number when the table is given new data, with the new values", {
    page$pin_key(row_css("rt", 1))
    page$wait_reported("rt_pin", "v.state === 'pinned'")
    expect_match(page$text(pin_css()), "Owls")
    poke("fresh")
    page$wait_text(pin_css(), "Lynx")
    expect_true(after_row(row_css("rt", 1)))
    expect_identical(page$count("#rt [data-hc-panel]"), 1L)
    expect_identical(page$pinned(), "rt/row/1")
    page$close_all()
  })

  it("keeps a panel inside a phone's width, and takes the page's colours in the dark", {
    page$evaluate("window.scrollTo(0, 0); 0")
    page$pin_key(row_css("dtc", 1))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    page$viewport(375, 700)
    page$wait_until(sprintf("document.querySelector('%s').getBoundingClientRect().right <= 376", pin_css()))
    # The page does not scroll sideways because of the panel, and the panel is not wider than the table's visible part.
    expect_identical(page$evaluate("document.documentElement.scrollWidth <= window.innerWidth + 1"), TRUE)
    expect_identical(
      page$evaluate(sprintf(
        "document.querySelector('%s').closest('.hc-panel-box').getBoundingClientRect().width <= document.querySelector('#dtc .dataTables_wrapper').clientWidth + 1",
        pin_css()
      )),
      TRUE
    )
    page$viewport(900, 700)
    background <- function() {
      page$style(pin_css(), "backgroundColor")
    }
    light <- background()
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    page$settle()
    expect_false(identical(background(), light))
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'light'); 0")
    page$close_all()
  })

  it("keeps the panel of a DT that scrolls sideways as wide as its visible part, at the left edge, on a phone", {
    page$viewport(375, 700)
    withr::defer(page$viewport(900, 700))
    page$wait_count("#dtx tbody tr[<attr:id>]", 3)
    page$pin_key(row_css("dtx", 2))
    page$wait_pinned()
    box <- function() {
      page$read(
        "(() => { const r = document.querySelector('#dtx .hc-panel-box').getBoundingClientRect(); const s = document.querySelector('#dtx .dataTables_scrollBody'); return { left: r.left, right: r.right, scroller: s.clientWidth, scrollWidth: s.scrollWidth }; })()"
      )
    }
    before <- box()
    expect_gt(before$scrollWidth, before$scroller)
    expect_lte(before$right, 376)
    page$evaluate("document.querySelector('#dtx .dataTables_scrollBody').scrollLeft = 250; 0")
    page$wait_until("document.querySelector('#dtx .dataTables_scrollBody').scrollLeft > 100")
    after <- box()
    expect_equal(after$left, before$left, tolerance = 2)
    expect_equal(after$right, before$right, tolerance = 2)
    page$close_all()
  })

  it("closes the newest panel on Escape from a row that has no pin of its own, as it does for a floating pin", {
    page$pin_key(row_css("dtc", 4))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    page$focus(row_css("dtc", 5))
    page$press("Escape", wait = 0)
    page$wait_reported("dtc_pin", "v.state === 'closed'")
    page$wait_count("[data-hc-panel]", 0)
  })

  it("draws no growth from the hint when a long form that shows on the pin is pinned in a panel", {
    page$evaluate(
      "window.morphs = 0; const animate = Element.prototype.animate; Element.prototype.animate = function (frames, ...rest) { if (this.classList?.contains('hc-tip-pin') && Array.isArray(frames) && frames.some((f) => 'width' in f || 'height' in f)) window.morphs += 1; return animate.call(this, frames, ...rest); }; 0"
    )
    page$evaluate("window.scrollTo(0, 0); 0")
    page$wait_until(sprintf(
      "document.querySelector('%s').getBoundingClientRect().top > 0",
      row_css("dtp", 2)
    ))
    # The engine holds a hint back for a moment after a tip closes: let the page go quiet first.
    page$settle()
    page$hover(row_css("dtp", 2))
    page$wait_for("#dtp [<attr:open>=hint]")
    # What the pin button does, without aiming at a button that follows the hint: the table layer makes the panel for the
    # row whose hint is open, and the engine draws the pinned tip into it.
    page$evaluate(
      with_attrs(
        "(() => { const row = document.querySelector('#dtp [<attr:open>=hint]'); Hovercraft.pin(row, { by: 'reader', via: 'click', into: Hovercraft.table.panelFor(row) }); })()"
      )
    )
    # The hint that was pinned (whichever row the pointer rested on) shows its long form at once, in its panel.
    page$wait_text(pin_css(), "The long form of")
    page$settle()
    expect_identical(page$count("#dtp [data-hc-panel]"), 1L)
    expect_match(page$pinned(), "^dtp/row/")
    expect_identical(page$evaluate("window.morphs"), 0L)
    page$mouse(5, 5)
    page$close_all()
  })

  it("gives the More button to the box of its own pin, also when a floating pin was opened first", {
    page$pin_key("#fl")
    page$wait_count(pin_css(), 1)
    page$pin_key(row_css("dtc", 4))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    page$wait_count("[data-hc-panel] .hc-more-strip-in", 1)
    # No button on the floating pin, which has no long form, and one in the panel.
    expect_identical(page$count(".hc-more-strip"), 1L)
    expect_identical(page$count("[data-hc-panel] .hc-more-strip"), 1L)
    page$close_all()
  })

  it("keeps the More button of a panel through a real close, a new pin and two sorts of the table", {
    close_button <- "[data-hc-panel] .hc-tip-close"
    page$pin_key(row_css("dtc", 3))
    page$wait_for(close_button)
    page$click_now(close_button)
    page$wait_count("[data-hc-panel]", 0)
    page$pin_key(row_css("dtc", 3))
    page$wait_count("[data-hc-panel] .hc-more-strip-in button", 1)
    page$click_now("[data-hc-panel] .hc-more-strip-in button")
    page$wait_text(pin_css(), "The long form of")
    for (order in c("asc", "desc")) {
      # The pointer rests on another row, whose hint closes in the middle of the draw: that event is where a button of ours
      # was once taken for the one of a row that had gone.
      page$scroll_to(row_css("dtc", 5))
      page$settle()
      page$hover(row_css("dtc", 5))
      page$wait_for("#dtc [<attr:open>=hint]")
      page$evaluate(sprintf("$('#dtc table').DataTable().order([1, '%s']).draw(); 0", order))
      page$settle()
    }
    expect_identical(page$pinned(), "dtc/row/3")
    expect_identical(page$count("[data-hc-panel]"), 1L)
    expect_identical(page$count("[data-hc-panel] .hc-more-strip-in button"), 1L)
    expect_identical(
      page$attr(".hc-more-strip-in button", "aria-expanded"),
      "true"
    )
    page$close_all()
  })

  it("lets go of the observers of a table's width when its panels go and when the table is drawn again", {
    observers <- function() page$evaluate("Hovercraft.table.stats().observers")
    page$pin_key(row_css("dtc", 2))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    expect_identical(observers(), 1L)
    for (i in 1:3) {
      poke("rerender")
      page$settle()
    }
    page$wait_until("Hovercraft.table.stats().observers === 1")
    page$close_all()
    page$wait_until("Hovercraft.table.stats().observers === 0")
    expect_identical(page$evaluate("Hovercraft.table.stats().panels"), 0L)
  })

  it("keeps the focus of a reader who left the panel out of it, and takes a reader who was in it back to the row", {
    page$pin_key(row_css("dtc", 3))
    page$wait_reported("dtc_pin", "v.state === 'pinned'")
    page$focus(pin_css())
    # The reader clicks an empty part of the page: focus is on the page, and a sort does not pull it back into the panel.
    page$mouse(5, 5, click = TRUE)
    page$wait_until("document.activeElement === document.body")
    page$evaluate("$('#dtc table').DataTable().order([1, 'asc']).draw(); 0")
    page$settle()
    expect_identical(
      page$evaluate("document.querySelector('[data-hc-panel]').contains(document.activeElement)"),
      FALSE
    )
    # The More button counts as the panel: a sort keeps focus there.
    page$focus("[data-hc-panel] .hc-more-strip-in button")
    page$evaluate("$('#dtc table').DataTable().order([1, 'desc']).draw(); 0")
    page$settle()
    expect_identical(
      page$evaluate("document.querySelector('[data-hc-panel]').contains(document.activeElement)"),
      TRUE
    )
    # The pin closes with focus inside: focus goes to the row, not to the page.
    page$focus(pin_css())
    page$evaluate(sprintf("Hovercraft.close(document.querySelector('%s')); 0", row_css("dtc", 3)))
    page$wait_count("[data-hc-panel]", 0)
    page$wait_until(sprintf("document.activeElement === document.querySelector('%s')", row_css("dtc", 3)))
  })

  it("says how many columns a reactable panel spans", {
    page$pin_key(row_css("rt", 1))
    page$wait_reported("rt_pin", "v.state === 'pinned'")
    # One cell for every cell of the row (the selection column is one).
    cells <- page$count(sprintf("%s > [role=cell]", row_css("rt", 1)))
    expect_gt(cells, 1L)
    expect_identical(
      page$attr("#rt [data-hc-panel] [role=cell]", "aria-colspan"),
      as.character(cells)
    )
    page$close_all()
  })
})

# The More/Less button and the close x of a panel look part of the card: the button inside the card at its bottom-right,
# below the text and in line with the padding; the x a comfortable size and centred on the first line (a plain card, and a
# card with a title that wraps to two lines). Both states of the button, in a narrow column, in DT and in reactable.
describe("the buttons of a row's panel", {
  scores <- team_scores(3)
  page <- local_app(
    function(scores) {
      long <- "The long form of {{ team }}. It runs a few lines so the card has some body to it and wraps at narrow widths."
      plain <- function() {
        tip_spec(
          "**{{ team }}**: {{ wins | number:0 }} wins",
          pin = TRUE,
          to = "in_place",
          more = tip_more(long, on = "button")
        )
      }
      titled <- function() {
        tip_spec(
          tip_template(
            tip_title("{{ team }}: a rather long title that needs two lines at a narrow width, {{ wins }} wins"),
            tip_text("Short body for {{ team }}.")
          ),
          pin = TRUE,
          to = "in_place",
          more = tip_more(long, on = "button")
        )
      }
      ui <- bslib::page_fluid(
        use_hovercraft(max_pins = 6),
        shiny::div(
          style = "max-width: 360px",
          DT::DTOutput("dt"),
          DT::DTOutput("dtt"),
          reactable::reactableOutput("rt"),
          reactable::reactableOutput("rtt"),
          DT::DTOutput("topped")
        )
      )
      server <- function(input, output, session) {
        dt <- function(rows, id) {
          DT::renderDT(
            tip_table(DT::datatable(scores, rownames = FALSE, options = list(dom = "t")), rows = rows, id = id),
            server = FALSE
          )
        }
        rt <- function(rows, id) {
          reactable::renderReactable(tip_table(reactable::reactable(scores), rows = rows, id = id))
        }
        output$dt <- dt(plain(), "dt")
        output$dtt <- dt(titled(), "dtt")
        output$rt <- rt(plain(), "rt")
        output$rtt <- rt(titled(), "rtt")
        top <- tip_spec("{{ team }}", pin = TRUE, to = "in_place", more = tip_more(long, where = "top"))
        output$topped <- dt(top, "topped")
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  measure <- function(id) {
    page$read(sprintf(
      "(() => {
        const panel = document.querySelector('#%s [data-hc-panel]');
        const card = panel.querySelector('.hc-tip');
        const rect = (el) => { const r = el.getBoundingClientRect(); return { top: r.top, bottom: r.bottom, left: r.left, right: r.right }; };
        const lines = document.createRange();
        lines.selectNodeContents(card.querySelector('.hc-tip-title, .hc-tip-text'));
        const rows = [...lines.getClientRects()];
        // A pinned card's padding is on its scrolling part.
        const style = getComputedStyle(card.querySelector('.hc-tip-scroll'));
        const x = rect(card.querySelector('.hc-tip-close'));
        const texts = [...card.querySelectorAll('.hc-tip-text')];
        return {
          card: rect(card),
          inner_right: card.getBoundingClientRect().right - parseFloat(style.paddingRight) - parseFloat(style.borderRightWidth),
          button: rect(panel.querySelector('.hc-more-strip-in button')),
          text_bottom: texts[texts.length - 1].getBoundingClientRect().bottom,
          x_centre: (x.top + x.bottom) / 2,
          x_height: x.bottom - x.top,
          heights: [...card.querySelectorAll('.hc-tip-button')].map((n) => n.getBoundingClientRect().height),
          x_left: x.left,
          first_line_right: rows[0].right,
          first_line_centre: (rows[0].top + rows[0].bottom) / 2,
          first_lines: rows.length
        };
      })()",
      id
    ))
  }
  it("stay inside the card under a preset that puts them over the edge", {
    withr::defer(page$close_all())
    page$pin_key(row_css("dt", 2))
    page$wait_for("#dt [data-hc-panel] .hc-tip-buttons")
    past <- page$evaluate(paste0(
      "(() => { const card = document.querySelector('#dt [data-hc-panel] .hc-tip');",
      " card.style.setProperty('--hc-i-tip-slot-at', '-12px');",
      " return card.querySelector('.hc-tip-buttons').getBoundingClientRect().right -",
      " card.getBoundingClientRect().right; })()"
    ))
    expect_lte(past, 0)
  })

  for (id in c("dt", "dtt", "rt", "rtt")) {
    it(paste("sit inside the card and on its first line:", id), {
      withr::defer(page$close_all())
      page$pin_key(row_css(id, 2))
      button <- sprintf("#%s [data-hc-panel] .hc-more-strip-in button", id)
      page$wait_for(button)
      for (state in c("closed", "open")) {
        if (state == "open") {
          page$click_now(button)
          page$wait_text(sprintf("#%s [data-hc-panel] .hc-tip", id), "long form of Foxes")
        }
        m <- measure(id)
        info <- paste(id, state, js_value(m))
        # Inside the card, below the text, and at the right padding line (the strip is not narrowed by the floated x).
        expect_gte(m$button$top, m$card$top, label = info)
        expect_lte(m$button$bottom, m$card$bottom, label = info)
        expect_gte(m$button$top, m$text_bottom, label = info)
        expect_lte(abs(m$button$right - m$inner_right), 3, label = info)
        # The x: a target of 28px or more, on the first line.
        expect_gte(m$x_height, 28, label = info)
        expect_lte(m$first_line_right, m$x_left, label = info)
        expect_lte(abs(m$x_centre - m$first_line_centre), 3, label = info)
        if (id %in% c("dtt", "rtt")) {
          expect_gte(m$first_lines, 2, label = info)
        }
      }
    })
  }

  it("draws More in the corner at Close's size", {
    withr::defer(page$close_all())
    page$pin_key(with_attrs("#topped tbody tr[<attr:id>=\"topped/row/2\"]"))
    page$wait_for("#topped [data-hc-panel] .hc-more-slot")
    page$settle()
    sizes <- page$evaluate(
      "[...document.querySelectorAll('#topped [data-hc-panel] .hc-tip-button')].map((n) => n.getBoundingClientRect().height).join(' ')"
    )
    sizes <- as.numeric(strsplit(sizes, " ")[[1]])
    expect_length(sizes, 2L)
    expect_identical(sizes[[1]], sizes[[2]])
  })

  for (id in c("dt", "rt")) {
    it(paste("opens under its row from the pin button in the hint:", id), {
      withr::defer(page$close_all())
      # The row is scrolled to the middle and waited for until it rests there: a row read while the page was still
      # scrolling (it sat above the window at -13 px) was never under the pointer.
      page$hover_in_view(row_css(id, 2))
      page$wait_pin_button()
      at <- page$centre(hint_css(".hc-tip-handle"))
      page$mouse(at[[1]], at[[2]], click = TRUE)
      page$wait_for(sprintf("#%s [data-hc-panel] .hc-tip[data-side=\"in\"]", id))
    })
  }
})
