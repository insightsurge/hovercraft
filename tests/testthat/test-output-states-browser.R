skip_if_no_browser("DT")

# The state labels of a tip output end on what the output shows (#233, #234): no "Loading..." under an output that has
# drawn, and no "Nothing to show." under a validate() message. Shiny draws a value or an error it already holds, when it
# binds an output again, without sending an event, and the slot takes its state from what Shiny holds.
describe("the state labels of a tip output", {
  app <- start_app(function() {
    item <- function(id, label, more) {
      tip_on(
        htmltools::tags$div(label, id = id, tabindex = "0", class = "p-2 border", style = "width: 12rem"),
        paste(label, "tip"),
        id = paste0(id, "_tip"),
        pin = TRUE,
        more = more
      )
    }
    ui <- bslib::page_fluid(
      htmltools::tags$div(
        style = "padding: 30px 20px; display: flex; gap: 20px",
        item("again", "Again", tip_template(tip_output("drawn", keep_alive = FALSE))),
        item("checked", "Checked", tip_template(tip_output("checked_msg"))),
        item("stopped", "Stopped", tip_template(tip_output("stopped_msg")))
      ),
      DT::DTOutput("rows"),
      shiny::textOutput("drawn"),
      shiny::textOutput("checked_msg"),
      shiny::textOutput("stopped_msg"),
      DT::DTOutput("inner"),
      shiny::textOutput("stopped_in_card")
    )
    server <- function(input, output, session) {
      output$drawn <- shiny::renderText("Drawn text")
      output$checked_msg <- shiny::renderText(shiny::validate(shiny::need(FALSE, "Pick a row first")))
      output$stopped_msg <- shiny::renderText(shiny::req(FALSE))
      output$stopped_in_card <- shiny::renderText(shiny::req(FALSE))
      output$inner <- DT::renderDT(DT::datatable(data.frame(x = 1:3), options = list(dom = "t")))
      output$rows <- DT::renderDT(tip_table(
        DT::datatable(data.frame(team = c("Owls", "Foxes")), rownames = FALSE, options = list(dom = "t")),
        rows = tip_spec(
          "{{ team }}",
          more = tip_template(tip_output("inner"), tip_output("stopped_in_card")),
          pin = TRUE,
          to = "in_place"
        ),
        id = "rows"
      ))
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- engine_names()$css
  # The slot of an output in the tip on show: its state, and whether its loading or empty label shows.
  slot_js <- function(id, test) {
    sprintf(
      paste0(
        "(() => { const o = [...document.querySelectorAll('[data-hc-output=\"%s\"]')].find((n) => n.closest('.%s-pin'));",
        " if (!o) return false; const shows = (c) => { const n = o.querySelector(c); return !!n && !n.hidden; };",
        " return %s; })()"
      ),
      id,
      css,
      test
    )
  }
  # Pins the item with the pin key and opens its long form with the M key, until the output's slot is in the tip.
  open_long <- function(selector, output) {
    page$pin_key(selector)
    expect_true(page$wait_pinned())
    page$press("m", until = slot_js(output, "true"))
  }
  close_all <- function() {
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  }

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("shows a keep_alive = FALSE output again with no Loading label when its tip opens a second time", {
    open_long("#again", "drawn")
    expect_true(page$wait_until(slot_js("drawn", "o.dataset.state === 'ready' && !shows('.hc-output-loading')")))
    close_all()
    open_long("#again", "drawn")
    expect_true(page$wait_until(slot_js(
      "drawn",
      "o.dataset.state === 'ready' && !shows('.hc-output-loading') && o.textContent.includes('Drawn text')"
    )))
    close_all()
  })

  it("shows a validate() message alone, and the empty label for req()", {
    open_long("#checked", "checked_msg")
    expect_true(page$wait_until(slot_js(
      "checked_msg",
      "o.dataset.state === 'ready' && !shows('.hc-output-empty') && o.textContent.includes('Pick a row first')"
    )))
    close_all()
    open_long("#stopped", "stopped_msg")
    expect_true(page$wait_until(slot_js(
      "stopped_msg",
      "o.dataset.state === 'empty' && shows('.hc-output-empty') && !shows('.hc-output-loading')"
    )))
    close_all()
  })

  it("shows a row card's outputs computed before it opened with no Loading label", {
    page$pin_key(with_attrs("#rows tbody tr[<attr:id>=\"rows/row/1\"]"))
    expect_true(page$wait_pinned())
    page$press("m", until = slot_js("inner", "true"))
    expect_true(page$wait_until(slot_js(
      "inner",
      "o.dataset.state === 'ready' && !shows('.hc-output-loading') && !!o.querySelector('table')"
    )))
    expect_true(page$wait_until(slot_js(
      "stopped_in_card",
      "o.dataset.state === 'empty' && !shows('.hc-output-loading')"
    )))
    close_all()
  })
})
