skip_if_no_browser("DT")


# A selectize list in a DT row card shown in place takes a pick from the mouse (#231). The card's row keeps DT from
# seeing a press in the card (DT selects rows on mousedown), and hands the press to the page's jQuery handlers, where
# selectize listens for it. The picks are made with real mouse presses; DT's own selection must not move. A click on a
# button in the card, single or double, reaches a handler the page delegates on `document` in the same way (#239).
describe("a selectize and a delegated handler in a DT row card shown in place", {
  scores <- team_scores(3)
  page <- local_app(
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
        output$seen <- seen_inputs(input, "^(pick|picks|went|doubled)$|_(rows_selected|cell_clicked)$")
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  # Pins the row with the pin key and opens the card's long form.
  open_card <- function(id) {
    # The pin key pins the row whose hint is on show before the one that has the focus, and the last press left the pointer
    # on a row (the engine opens its hint 300 ms after the pointer settles). So the pointer goes off the table and the
    # hint closes first, and the wait below names the row that took the pin: a card opened on another row sits where
    # a selectize list can lie under the next table.
    page$mouse(5, 5)
    page$wait_closed()
    page$pin_key(row_css(id, 1))
    page$wait_attr(row_css(id, 1), engine_attribute("open"), "pin")
    page$wait_for("[data-hc-panel] .hc-more-strip-in button")
    page$click_now(
      "[data-hc-panel] .hc-more-strip-in button",
      until = "document.querySelector('[data-hc-panel] #pick + .selectize-control') !== null"
    )
    # The output was last shown in another row's card: it says "Loading…" over it until the server answers for this row,
    # or for about 1.5 s when the server sends nothing new (it does not read the open row here).
    page$wait_until(
      "document.querySelector('[data-hc-panel] [data-hc-output=pickers]')?.dataset.state === 'ready'"
    )
  }
  # Opens a selectize's list with the mouse, then picks the option with this value with the mouse.
  pick <- function(input, value) {
    page$click_at(sprintf("#%s + .selectize-control .selectize-input", input))
    # The list is open (selectize marks its control) before an option is looked for.
    page$wait_for(sprintf("#%s + .selectize-control .selectize-input.dropdown-active", input))
    option <- sprintf("#%s + .selectize-control .selectize-dropdown .option[data-value=\"%s\"]", input, value)
    page$wait_until(sprintf(
      "(() => { const o = document.querySelector('%s'); return !!o && o.getBoundingClientRect().height > 0; })()",
      option
    ))
    page$click_at(option)
  }

  page$wait_for(row_css("many", 3))

  it("takes a pick, single and multiple, and leaves DT's single selection alone", {
    page$click_at(sprintf("%s td", row_css("one", 3)))
    page$wait_reported("one_rows_selected", "JSON.stringify([].concat(v)) === '[3]'")
    page$wait_reported("one_cell_clicked", "v && v.row === 3")
    clicked <- page$reported("one_cell_clicked")
    # The pointer rests on row 3, whose hint opens after the engine's 300 ms delay (no signal says the timer has run
    # out). The card must still open on row 1, as it does on a slow runner, where this delay is spent on the round trip.
    page$hold(0.6)
    open_card("one")
    pick("pick", "b")
    page$wait_reported("pick", "v === 'b'")
    pick("picks", "c")
    page$wait_reported("picks", "JSON.stringify([].concat(v)) === '[\"c\"]'")
    expect_identical(as.integer(unlist(page$reported("one_rows_selected"))), 3L)
    expect_identical(page$reported("one_cell_clicked"), clicked)
    expect_false(page$evaluate("document.querySelector('[data-hc-panel]').classList.contains('selected')"))
    page$reset()
  })

  it("hands a click on a button in the card to a handler delegated on document, and leaves DT's inputs alone", {
    page$click_at(sprintf("%s td", row_css("one", 2)))
    page$wait_reported("one_rows_selected", "JSON.stringify([].concat(v)) === '[2]'")
    page$wait_reported("one_cell_clicked", "v && v.row === 2")
    clicked <- page$reported("one_cell_clicked")
    # The pointer rests on row 2: its hint opens after the engine's delay, before the card opens on row 1.
    page$wait_open()
    open_card("one")
    page$click_at("[data-hc-panel] .card-go")
    page$wait_reported("went", "v === 1")
    page$click_at("[data-hc-panel] .card-go")
    page$wait_reported("went", "v === 2")
    page$click_at("[data-hc-panel] .card-go", clicks = 2L)
    page$wait_reported("doubled", "v === 1")
    page$wait_reported("went", "v === 4")
    expect_identical(as.integer(unlist(page$reported("one_rows_selected"))), 2L)
    expect_identical(page$reported("one_cell_clicked"), clicked)
    page$reset()
  })

  it("takes a pick and leaves DT's multiple selection alone", {
    page$click_at(sprintf("%s td", row_css("many", 2)))
    page$wait_reported("many_rows_selected", "JSON.stringify([].concat(v)) === '[2]'")
    open_card("many")
    pick("pick", "c")
    page$wait_reported("pick", "v === 'c'")
    expect_identical(as.integer(unlist(page$reported("many_rows_selected"))), 2L)
    page$reset()
  })
})

# A DT with `scrollX = TRUE` in a DT row card shown in place (#260): the card takes its width from the row's table, not
# from the scroll box of the table it holds, which would shrink it to nothing.
describe("a scrollX DT in a DT row card shown in place", {
  teams <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  page <- local_app(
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
  row <- "#teams tbody tr[<attr:id>=\"teams/row/1\"]"
  inner <- "[data-hc-panel] .dataTables_scrollBody"

  page$wait_for(row)

  it("is as wide as the row's table, and the table it holds scrolls sideways", {
    page$pin_key(row)
    page$wait_for("[data-hc-panel] .hc-more-strip-in button")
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
    page$close_all()
    page$wait_count("[data-hc-panel]", 0)
  })
})
