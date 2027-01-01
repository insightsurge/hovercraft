skip_if_no_browser()

# tip_on(pin = ) and the pin and copy inputs in a running Shiny app: the button in the hint's corner, the pin key, a
# pin that the item's own click never makes, a pin by click, a Copy button, the inputs, a module and a narrow window.
describe("pins in a Shiny app", {
  page <- local_app(function() {
    snippet <- tip_define(
      snippet = tip_template(
        tip_title("{{ label }}"),
        tip_text("Query used"),
        tip_code("sql", language = "sql", copy = TRUE)
      )
    )
    row <- function(id, label, ...) {
      focusable(label, id, ..., width = "18rem")
    }
    show <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, null = "null")
    module_ui <- function(id) {
      ns <- shiny::NS(id)
      shiny::tagList(
        tip_on(row(ns("row"), "Module row"), "Module tip", id = ns("m_tip"), pin = TRUE, events = c("hint", "pin")),
        shiny::verbatimTextOutput(ns("seen"))
      )
    }
    module_server <- function(id) {
      shiny::moduleServer(id, function(input, output, session) {
        output$seen <- shiny::renderText(show(list(hint = input$m_tip_hint$state, pin = input$m_tip_pin$state)))
      })
    }
    ui <- bslib::page_fluid(
      snippet,
      htmltools::tags$div(
        style = "padding: 70px 20px; display: flex; flex-direction: column; gap: 26px; align-items: flex-start",
        tip_on(
          row(
            "row_a",
            "Row A",
            onclick = "window.rowClicks = (window.rowClicks || 0) + 1; Shiny.setInputValue('row_click', Date.now())"
          ),
          "Row A says something short.",
          id = "a_tip",
          pin = TRUE,
          events = c("hint", "pin")
        ),
        tip_on(row("row_b", "Row B"), "Row B pins on a click.", id = "b_tip", pin = "click", events = "pin"),
        tip_on(
          row("row_c", "Row C"),
          "Row C is a hint only, with a longer sentence that wraps onto a second line so the corner shows.",
          id = "c_tip"
        ),
        tip_on(
          row("row_d", "Row D"),
          paste(
            "Row D is pinnable and its sentence is long enough to wrap onto more than one line in the hint box,",
            "so the button sits by the first line only."
          ),
          id = "d_tip",
          pin = TRUE
        ),
        tip_on(
          row("row_e", "Row E"),
          template = "snippet",
          record = list(label = "Query", sql = "SELECT 1;"),
          id = "e_tip",
          pin = TRUE,
          events = c("pin", "copy")
        ),
        tip_on(
          row("row_f", "Row F"),
          "Row F slides in.",
          id = "f_tip",
          pin = TRUE,
          style = tip_style(motion = "slide")
        ),
        tip_on(
          row(
            "row_g",
            "Row G",
            tip_on(
              htmltools::tags$span("Cell G", id = "cell_g", style = "margin-left: 4rem", class = "px-1 border"),
              "Cell G is a plain tip.",
              id = "g_cell_tip"
            )
          ),
          "Row G is pinnable.",
          id = "g_tip",
          pin = TRUE
        ),
        htmltools::tags$div(
          style = "display: flex; gap: 12px",
          tip_on(
            htmltools::tags$div(
              "Stack A",
              id = "stack_a",
              tabindex = "0",
              class = "p-2 border",
              style = "width: 8rem"
            ),
            paste(
              "Stack A is a pinned tip whose box is wide and tall enough",
              "to overlap a neighbour's hint in the middle."
            ),
            id = "stack_a_tip",
            pin = TRUE
          ),
          tip_on(
            htmltools::tags$div(
              "Stack B",
              id = "stack_b",
              tabindex = "0",
              class = "p-2 border",
              style = "width: 8rem"
            ),
            paste(
              "Stack B is a hint whose box overlaps the pinned tip next to it",
              "so the pointer's hint stays on top."
            ),
            id = "stack_b_tip",
            pin = TRUE
          )
        ),
        shiny::actionButton("show_a", "Show A"),
        shiny::actionButton("open_modal", "Open modal"),
        htmltools::tags$input(id = "field", type = "text", placeholder = "type here"),
        module_ui("m"),
        shiny::verbatimTextOutput("seen_a"),
        shiny::verbatimTextOutput("seen_b"),
        shiny::verbatimTextOutput("seen_c"),
        shiny::verbatimTextOutput("seen_e"),
        shiny::verbatimTextOutput("seen_modal")
      )
    )
    server <- function(input, output, session) {
      output$seen_a <- shiny::renderText(show(list(
        hint = input$a_tip_hint$state,
        hint_by = input$a_tip_hint$by,
        hint_reason = input$a_tip_hint$reason,
        pin = input$a_tip_pin,
        click = !is.null(input$row_click)
      )))
      output$seen_b <- shiny::renderText(show(input$b_tip_pin))
      output$seen_c <- shiny::renderText(show(list(
        hint = input$c_tip_hint,
        pin = input$c_tip_pin,
        copy = input$c_tip_copy
      )))
      output$seen_e <- shiny::renderText(show(list(
        pin = input$e_tip_pin$state,
        copy = input$e_tip_copy
      )))
      output$seen_modal <- shiny::renderText(show(input$modal_tip_pin$state))
      shiny::observeEvent(input$show_a, tip_show("a_tip"))
      shiny::observeEvent(input$open_modal, {
        shiny::showModal(shiny::modalDialog(
          tip_on(row("row_modal", "Modal row"), "Modal tip", id = "modal_tip", pin = TRUE, events = "pin"),
          title = "A modal",
          easyClose = TRUE
        ))
      })
      module_server("m")
    }
    shiny::shinyApp(ui, server)
  })
  css <- engine_names()$css
  read <- function(id) page$text(sprintf("#%s", id))
  strip <- ".hc-tip-handle"
  # The first line of the hint's words, as a rectangle, and the second line's top (or NA): where the button must not be.
  lines <- function() {
    page$read(sprintf(
      "(() => { const hint = document.querySelector('%s'); const rows = new Map(); const walk = document.createTreeWalker(hint, NodeFilter.SHOW_TEXT); for (let n = walk.nextNode(); n; n = walk.nextNode()) { const range = document.createRange(); range.selectNodeContents(n); for (const r of range.getClientRects()) { const key = Math.round(r.top); const row = rows.get(key) ?? { left: Infinity, right: 0 }; row.left = Math.min(row.left, r.left); row.right = Math.max(row.right, r.right); rows.set(key, row); } } const tops = [...rows.keys()].sort((a, b) => a - b); return { first_left: rows.get(tops[0]).left, first_right: rows.get(tops[0]).right, second_top: tops[1] ?? null, second_right: tops[1] === undefined ? null : rows.get(tops[1]).right, count: tops.length }; })()",
      hint_css()
    ))
  }
  # Closes the pinned tip with Escape and waits until it is gone.
  close_pin <- function() {
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  }

  it("draws a button in the corner of the hint of an item that can pin, and none on a hint with no pin", {
    page$let_go()
    page$hover("#row_c")
    expect_true(page$evaluate(
      "document.querySelector('.hc-tip:not(.hc-tip-pin):not([hidden]) .hc-tip-handle') === null"
    ))
    page$let_go()
    expect_identical(page$hover("#row_a"), "Row A says something short.")
    page$wait_pin_button()
    hint <- page$rect(hint_css())
    button <- page$rect(strip)
    expect_gte(button$left, hint$left)
    expect_lte(button$right, hint$right)
    expect_gte(button$top, hint$top)
    expect_lte(button$bottom, hint$bottom)
    expect_lt(hint$right - button$right, 8)
    expect_lt(button$top - hint$top, 8)
    expect_lt(lines()$first_right, button$left)
    # A one-sentence tip keeps its one line, with the button at the end of it.
    expect_equal(lines()$count, 1)
  })

  it("pins when the button is pressed, without a click on the item, and tells the server who and how", {
    page$let_go()
    page$hover("#row_a")
    page$wait_pin_button()
    before <- page$evaluate("window.rowClicks || 0")
    page$click_at(strip)
    page$wait_pinned()
    expect_equal(page$evaluate("window.rowClicks || 0"), before)
    page$wait_text(
      "#seen_a",
      like = "\"pin\":\\{\"state\":\"pinned\",\"text\":\"Row A says something short.\",\"by\":\"reader\",\"via\":\"click\""
    )
    # The pinned tip keeps the engine's own close button; the pin button belongs to the hint.
    expect_true(page$evaluate(
      "document.querySelector('.hc-tip:not(.hc-tip-pin):not([hidden]) .hc-tip-handle') === null"
    ))
    expect_true(page$evaluate(sprintf("document.querySelector('%s .%s-close') !== null", pin_css(), css)))
    page$press("Escape", wait = 0)
    page$wait_text("#seen_a", like = "\"state\":\"closed\"")
  })

  it("pins by the pin key while the focus is on the item, and nowhere else", {
    page$let_go()
    page$focus("#row_c")
    page$press("p", wait = 0.6) # the key must pin nothing: nothing happening has no signal
    expect_true(page$evaluate(sprintf("document.querySelector('%s') === null", pin_css())))
    page$focus("#field")
    page$press("p", wait = 0.6) # the key must pin nothing: nothing happening has no signal
    expect_true(page$evaluate(sprintf("document.querySelector('%s') === null", pin_css())))
    page$blur()
    page$press("p", wait = 0.6) # the key must pin nothing: nothing happening has no signal
    expect_true(page$evaluate(sprintf("document.querySelector('%s') === null", pin_css())))
    page$focus("#row_a")
    page$press("p", wait = 0)
    page$wait_pinned()
    page$wait_text("#seen_a", like = "\"by\":\"reader\",\"via\":\"key\"")
    page$press("Escape", wait = 0)
    page$wait_unpinned()
  })

  it("pins on a click of the item when pin is \"click\"", {
    page$let_go()
    page$click("#row_b", wait = 0)
    page$wait_pinned()
    page$wait_text("#seen_b", like = "\"state\":\"pinned\".*\"by\":\"reader\",\"via\":\"click\"")
    close_pin()
  })

  it("sends an input only to a tag that asked for it", {
    page$let_go()
    page$hover("#row_c")
    page$click("#row_c", wait = 0.7) # a click that must send nothing: nothing happening has no signal
    page$settle()
    expect_identical(read("seen_c"), "{\"hint\":null,\"pin\":null,\"copy\":null}")
    page$let_go()
    page$hover("#row_a")
    page$wait_text("#seen_a", like = "\"hint\":\"shown\"")
  })

  it("copies the code of a pinned tip, and tells the server, also where the clipboard is closed to a page", {
    page$let_go()
    page$evaluate(
      "Object.defineProperty(window, 'isSecureContext', { value: false }); window.copyFired = 0; document.addEventListener('copy', () => { window.copyFired += 1; }, true)"
    )
    page$scroll_to("#row_e")
    page$hover("#row_e")
    page$wait_pin_button()
    page$click_at(strip)
    # The pinned tip grows out of the hint (200 ms), and its Copy button is there from the start: a box read while it
    # grows moves before the click lands, and on a slow runner the click missed it and copied nothing. Wait until the
    # tip is at rest and the button is what lies under its own middle.
    copy <- sprintf("%s .%s-copy", pin_css(), css)
    page$wait_until(sprintf(
      paste(
        "(() => { const b = document.querySelector('%s'); const c = b?.querySelector('.%s-copy'); if (!c) return false;",
        "if (b.dataset.joinDrawing || b.getAnimations({ subtree: true }).length) return false;",
        "const r = c.getBoundingClientRect(); return document.elementFromPoint((r.left + r.right) / 2,",
        "(r.top + r.bottom) / 2) === c; })()"
      ),
      pin_css(),
      css
    ))
    page$click_at(copy)
    page$wait_text(
      "#seen_e",
      like = "\"copy\":\\{\"field\":\"sql\",\"block\":0,\"ok\":true,\"by\":\"reader\",\"via\":\"click\"\\}"
    )
    expect_equal(page$evaluate("window.copyFired"), 1)
    page$wait_text("#seen_e", like = "\"pin\":\"pinned\"")
    close_pin()
  })

  it("works inside a module, with the id as the module's own", {
    page$let_go()
    page$scroll_to("#m-row")
    page$hover("#m-row")
    page$wait_text("#m-seen", like = "\"hint\":\"shown\"")
    page$click_at(strip)
    page$wait_text("#m-seen", like = "\"pin\":\"pinned\"")
    close_pin()
  })

  it("closes the hint, as a reader's leave, when the pointer goes from the button to the page", {
    page$let_go()
    page$hover("#row_a")
    page$wait_pin_button()
    page$point_at(strip)
    page$hold(0.4) # the hint must stay open past the engine's close delay
    expect_true(page$evaluate(sprintf("document.querySelector('%s') !== null", hint_css())))
    page$mouse(690, 520, FALSE)
    page$wait_text(
      "#seen_a",
      like = "\"hint\":\"hidden\",\"hint_by\":\"reader\",\"hint_reason\":\"leave\""
    )
    page$wait_gone(hint_css(".hc-tip-handle"))
  })

  it("keeps a hint that the server asked to show open when the pointer passes over the button", {
    page$let_go()
    # Not scrolled to the button: the hint of a row that is out of view is not drawn, and so has no button to pass over.
    page$click_now("#show_a")
    page$wait_pin_button()
    page$point_at(strip)
    page$hold(0.3) # the pointer rests on the button for a moment, as a reader's does
    page$mouse(690, 520, FALSE)
    page$hold(0.5) # then leaves it: the hint must still be open after the engine's close delay (100 ms)
    expect_true(page$evaluate(sprintf("document.querySelector('%s') !== null", hint_css())))
    page$wait_text("#seen_a", like = "\"hint\":\"shown\",\"hint_by\":\"host\"")
    page$press("Escape", wait = 0)
    page$wait_closed()
  })

  it("puts the button in the left corner, and the room beside it, on a right-to-left page", {
    page$let_go()
    page$evaluate("document.documentElement.dir = 'rtl'")
    page$hover("#row_d")
    page$wait_pin_button()
    hint <- page$rect(hint_css())
    button <- page$rect(strip)
    expect_lt(button$left - hint$left, 8)
    expect_gt(lines()$first_left, button$right - 1)
    page$evaluate("document.documentElement.dir = 'ltr'")
  })
})
