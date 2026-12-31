skip_if_no_browser("DT")

# A real press and release of the mouse (`clicks` of them) at the middle of the element, scrolled into view first.
mouse_on <- function(page, selector, clicks = 1L) {
  json <- jsonlite::toJSON(selector, auto_unbox = TRUE)
  # The element's box and whether its middle is on the element itself (scrolling it into view while it is not), as one
  # step in the page, so the press goes where the element is at that moment.
  look <- sprintf(
    paste0(
      "(() => { const n = document.querySelector(%s); if (!n) return null; const r = n.getBoundingClientRect();",
      " const at = document.elementFromPoint(r.x + r.width / 2, r.y + r.height / 2);",
      " const hit = !!at && (n.contains(at) || at.contains(n));",
      " if (!hit) n.scrollIntoView({ block: 'center', behavior: 'instant' });",
      " return { hit, box: [r.x, r.y, r.width, r.height].join(), at: [r.x + r.width / 2, r.y + r.height / 2] }; })()"
    ),
    json
  )
  # The two tables draw one after the other, and a selectize list is placed after it opens and scrolls its active
  # option into view: wait until the middle of the element is on the element itself and its box is where it was at the
  # poll before, on two polls in a row, so a list that is still opening or a table that redraws does not take the press
  # (#244: the press for the second list missed on macOS; #454: a pick on Ubuntu and macOS).
  previous <- NULL
  settled <- function() {
    now <- page$evaluate(look)
    still <- !is.null(now) && isTRUE(now$hit) && identical(now$box, previous)
    previous <<- now$box
    still
  }
  expect_true(wait_polls(settled, browser_wait()))
  # The press goes where the element is now, read in the same step that checks it is there.
  now <- page$evaluate(look)
  expect_true(isTRUE(now$hit), info = paste("the middle of", selector, "is not on it"))
  page$mouse(now$at[[1]], now$at[[2]], click = TRUE, clicks = clicks)
}


# A selectize list in a DT row card shown in place takes a pick from the mouse (#231). The card's row keeps DT from
# seeing a press in the card (DT selects rows on mousedown), and hands the press to the page's jQuery handlers, where
# selectize listens for it. The picks are made with real mouse presses; DT's own selection must not move. A click on a
# button in the card, single or double, reaches a handler the page delegates on `document` in the same way (#239).
describe("a selectize and a delegated handler in a DT row card shown in place", {
  scores <- data.frame(team = c("Owls", "Foxes", "Hares"), wins = c(7, 5, 2))
  app <- start_app(
    function(scores) {
      card <- function() {
        tip_spec(
          "**{{ team }}**",
          more = tip_template(tip_output("pickers")),
          pin = TRUE,
          events = "pin",
          to = "in_place"
        )
      }
      ui <- bslib::page_fluid(
        use_hovercraft(),
        # The app's own button answers through a handler delegated on the page, as many apps and widgets do.
        htmltools::tags$script(htmltools::HTML(
          "let went = 0; let doubled = 0;
          $(document).on('click', '.card-go', () => Shiny.setInputValue('went', ++went));
          $(document).on('dblclick', '.card-go', () => Shiny.setInputValue('doubled', ++doubled));"
        )),
        DT::DTOutput("one"),
        DT::DTOutput("many"),
        shiny::uiOutput("pickers"),
        shiny::verbatimTextOutput("seen")
      )
      server <- function(input, output, session) {
        table <- function(id, selection) {
          tip_table(
            DT::datatable(scores, rownames = FALSE, selection = selection, options = list(dom = "t")),
            rows = card(),
            id = id
          )
        }
        output$one <- DT::renderDT(table("one", "single"))
        output$many <- DT::renderDT(table("many", "multiple"))
        output$pickers <- shiny::renderUI(shiny::tagList(
          shiny::selectizeInput("pick", "One", c("a", "b", "c")),
          shiny::selectizeInput("picks", "Several", c("a", "b", "c"), multiple = TRUE),
          htmltools::tags$button(type = "button", class = "card-go", "Go")
        ))
        output$seen <- shiny::renderText({
          everything <- shiny::reactiveValuesToList(input)
          at <- names(everything) %in%
            c("pick", "picks", "went", "doubled") |
            grepl("_(rows_selected|cell_clicked)$", names(everything))
          jsonlite::toJSON(everything[at][order(names(everything[at]))], auto_unbox = TRUE, null = "null")
        })
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  page <- local_page(app$url, environment())
  dt_row <- function(id, n) sprintf(with_attrs("#%s tbody tr[<attr:id>=\"%s/row/%d\"]"), id, id, n)
  # Pins the row with the pin key and opens the card's long form.
  open_card <- function(id) {
    # The pin key pins the row whose hint is on show before the one that has the focus, and the last press left the pointer
    # on a row (the engine opens its hint 300 ms after the pointer settles). So the pointer goes off the table and the
    # hint closes first, and the wait below names the row that took the pin: a card opened on another row sits where
    # a selectize list can lie under the next table.
    page$mouse(5, 5)
    expect_true(page$wait_closed())
    page$pin_key(dt_row(id, 1))
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s')?.getAttribute('%s') === 'pin'",
      dt_row(id, 1),
      engine_attribute("open")
    )))
    expect_true(page$wait_until(
      "document.querySelector('[data-hc-panel] .hc-more-strip-in button') !== null"
    ))
    page$click_now(
      "[data-hc-panel] .hc-more-strip-in button",
      until = "document.querySelector('[data-hc-panel] #pick + .selectize-control') !== null"
    )
    # The output was last shown in another row's card: it says "Loading…" over it until the server answers for this row,
    # or for about 1.5 s when the server sends nothing new (it does not read the open row here).
    expect_true(page$wait_until(
      "document.querySelector('[data-hc-panel] [data-hc-output=pickers]')?.dataset.state === 'ready'"
    ))
  }
  # Closing the card hands the focus back to its row and moves the table below up under the pointer, which then opens
  # that row's hint after the engine's open delay. So the pointer is parked off the table and the hints are let go
  # before the next press, as in `test-table-pin-browser.R`.
  close_all <- function() {
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_until("document.querySelectorAll('[data-hc-panel]').length === 0"))
    page$evaluate("document.activeElement?.blur(); 0")
    page$mouse(5, 5)
    expect_true(page$wait_closed())
    # The engine's own timers, open and close delay, for the tip the pointer just left: no signal says they have run out.
    page$hold(0.4)
  }
  # Opens a selectize's list with the mouse, then picks the option with this value with the mouse.
  pick <- function(input, value) {
    mouse_on(page, sprintf("#%s + .selectize-control .selectize-input", input))
    # The list is open (selectize marks its control) before an option is looked for.
    expect_true(page$wait_until(sprintf(
      "document.querySelector('#%s + .selectize-control .selectize-input.dropdown-active') !== null",
      input
    )))
    option <- sprintf("#%s + .selectize-control .selectize-dropdown .option[data-value=\"%s\"]", input, value)
    expect_true(page$wait_until(sprintf(
      "(() => { const o = document.querySelector('%s'); return !!o && o.getBoundingClientRect().height > 0; })()",
      option
    )))
    mouse_on(page, option)
  }

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", dt_row("many", 3))))
  })

  it("takes a pick, single and multiple, and leaves DT's single selection alone", {
    mouse_on(page, sprintf("%s td", dt_row("one", 3)))
    expect_true(page$wait_reported("one_rows_selected", "JSON.stringify([].concat(v)) === '[3]'"))
    clicked <- page$reported("one_cell_clicked")
    # The pointer rests on row 3, whose hint opens after the engine's 300 ms delay (no signal says the timer has run
    # out). The card must still open on row 1, as it does on a slow runner, where this delay is spent on the round trip.
    page$hold(0.6)
    open_card("one")
    pick("pick", "b")
    expect_true(page$wait_reported("pick", "v === 'b'"))
    pick("picks", "c")
    expect_true(page$wait_reported("picks", "JSON.stringify([].concat(v)) === '[\"c\"]'"))
    expect_identical(as.integer(unlist(page$reported("one_rows_selected"))), 3L)
    expect_identical(page$reported("one_cell_clicked"), clicked)
    expect_false(page$evaluate("document.querySelector('[data-hc-panel]').classList.contains('selected')"))
    close_all()
  })

  it("hands a click on a button in the card to a handler delegated on document, and leaves DT's inputs alone", {
    mouse_on(page, sprintf("%s td", dt_row("one", 2)))
    expect_true(page$wait_reported("one_rows_selected", "JSON.stringify([].concat(v)) === '[2]'"))
    expect_true(page$wait_reported("one_cell_clicked", "v && v.row === 2"))
    clicked <- page$reported("one_cell_clicked")
    # The pointer rests on row 2: its hint opens after the engine's delay, before the card opens on row 1.
    expect_true(page$wait_open())
    open_card("one")
    mouse_on(page, "[data-hc-panel] .card-go")
    expect_true(page$wait_reported("went", "v === 1"))
    mouse_on(page, "[data-hc-panel] .card-go")
    expect_true(page$wait_reported("went", "v === 2"))
    mouse_on(page, "[data-hc-panel] .card-go", clicks = 2L)
    expect_true(page$wait_reported("doubled", "v === 1"))
    expect_true(page$wait_reported("went", "v === 4"))
    expect_identical(as.integer(unlist(page$reported("one_rows_selected"))), 2L)
    expect_identical(page$reported("one_cell_clicked"), clicked)
    close_all()
  })

  it("takes a pick and leaves DT's multiple selection alone", {
    mouse_on(page, sprintf("%s td", dt_row("many", 2)))
    expect_true(page$wait_reported("many_rows_selected", "JSON.stringify([].concat(v)) === '[2]'"))
    open_card("many")
    pick("pick", "c")
    expect_true(page$wait_reported("pick", "v === 'c'"))
    expect_identical(as.integer(unlist(page$reported("many_rows_selected"))), 2L)
    close_all()
  })
})

# A DT with `scrollX = TRUE` in a DT row card shown in place (#260): the card takes its width from the row's table, not
# from the scroll box of the table it holds, which would shrink it to nothing.
describe("a scrollX DT in a DT row card shown in place", {
  teams <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  app <- start_app(
    function(teams) {
      ui <- bslib::page_fluid(
        use_hovercraft(),
        DT::DTOutput("teams"),
        DT::DTOutput("detail")
      )
      server <- function(input, output, session) {
        output$teams <- DT::renderDT(tip_table(
          DT::datatable(teams, rownames = FALSE, options = list(dom = "t")),
          rows = tip_spec(
            "{{ team }}",
            pin = TRUE,
            to = "in_place",
            more = tip_template(tip_output("detail"))
          ),
          id = "teams"
        ))
        # Twenty named columns: wider than the page, so the table must scroll.
        wide <- as.data.frame(matrix(seq_len(60) * 1000, nrow = 3, dimnames = list(NULL, paste0("column_", 1:20))))
        output$detail <- DT::renderDT(DT::datatable(wide, options = list(scrollX = TRUE, dom = "t")))
      }
      shiny::shinyApp(ui, server)
    },
    teams = teams
  )
  page <- local_page(app$url, environment())
  row <- with_attrs("#teams tbody tr[<attr:id>=\"teams/row/1\"]")
  inner <- "[data-hc-panel] .dataTables_scrollBody"

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", row)))
  })

  it("is as wide as the row's table, and the table it holds scrolls sideways", {
    page$pin_key(row)
    expect_true(page$wait_until(
      "document.querySelector('[data-hc-panel] .hc-more-strip-in button') !== null"
    ))
    page$click_now(
      "[data-hc-panel] .hc-more-strip-in button",
      until = sprintf("document.querySelector('%s table tbody tr') !== null", inner)
    )
    # A sort draws the inner table again; the card is sized again when it does.
    page$click_now(
      "[data-hc-panel] .dataTables_scrollHead th:nth-child(2)",
      until = "document.querySelector('[data-hc-panel] .dataTables_scrollHead th:nth-child(2)')?.getAttribute('aria-sort') !== null"
    )
    page$settle()
    outer <- page$rect("#teams .dataTables_wrapper")
    card <- page$rect(".hc-panel-box")
    expect_gt(card$width, outer$width - 40)
    scroll <- page$evaluate(sprintf(
      "(() => { const b = document.querySelector('%s'); return [b.clientWidth, b.scrollWidth]; })()",
      inner
    ))
    expect_gt(scroll[[1]], 200)
    expect_gt(scroll[[2]], scroll[[1]])
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_until("document.querySelectorAll('[data-hc-panel]').length === 0"))
  })
})
