skip_if_no_browser()

# The default `tip_more(pin = NULL)` (#258): More on the hint of a tip whose long form holds a Shiny output pins the
# tip, so a click on the output's controls does not close it. A long form of words alone does not pin.
describe("More on a hint whose long form holds an output", {
  app <- start_app(function() {
    item <- function(id) {
      htmltools::tags$div(id, id = id, tabindex = "0", class = "p-2 border", style = "width: 12rem")
    }
    ui <- bslib::page_fluid(
      htmltools::tags$div(
        style = "padding: 40px 20px; display: flex; gap: 40px",
        tip_on(item("live"), "Live tip", id = "live", pin = TRUE, more = tip_template(tip_output("controls"))),
        tip_on(item("words"), "Words tip", id = "words", pin = TRUE, more = "The long form, in words.")
      ),
      shiny::uiOutput("controls"),
      shiny::verbatimTextOutput("seen")
    )
    server <- function(input, output, session) {
      output$controls <- shiny::renderUI(shiny::actionButton("go", "Go"))
      output$seen <- shiny::renderText(jsonlite::toJSON(list(go = input$go %||% 0L), auto_unbox = TRUE))
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- tip_names()$css
  pinned_js <- sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)
  hint_more <- ".hovercraft-more-strip-hint button"

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("pins the tip, and a click on a control in the long form keeps it", {
    page$hover("#live")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint_more)))
    page$click_now(hint_more, until = pinned_js)
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s-pin [data-hc-output=controls]')?.dataset.state === 'ready' && document.querySelector('.%s-pin #go') !== null",
      css,
      css
    )))
    page$click_now("#go")
    expect_true(page$wait_reported("go", "v === 1"))
    expect_true(page$evaluate(pinned_js))
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  })

  it("opens a long form of words in the hint without pinning it", {
    page$hover("#words")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint_more)))
    page$click_now(
      hint_more,
      until = sprintf("document.querySelector('%s')?.textContent === 'Less'", hint_more)
    )
    expect_false(page$evaluate(pinned_js))
  })
})

# Pin on rest (#258): a hint that holds a Shiny output pins itself once the pointer has rested in it for 250 ms, so the
# click that follows lands in a pinned tip. A hint of words never pins, and a pin that is open already is not replaced.
describe("A hint that holds an output, with the pointer resting in it", {
  app <- start_app(function() {
    item <- function(id) {
      htmltools::tags$div(id, id = id, tabindex = "0", class = "p-2 border", style = "width: 12rem")
    }
    ui <- bslib::page_fluid(
      htmltools::tags$div(
        style = "padding: 40px 20px; display: flex; gap: 160px",
        tip_on(
          item("rest"),
          template = tip_template(tip_output("rest_controls")),
          id = "rest",
          pin = TRUE,
          events = "pin"
        ),
        tip_on(item("plain"), "Words only, to read.", id = "plain", pin = TRUE)
      ),
      shiny::uiOutput("rest_controls"),
      shiny::verbatimTextOutput("seen")
    )
    server <- function(input, output, session) {
      output$rest_controls <- shiny::renderUI(shiny::actionButton("go", "Go"))
      output$seen <- shiny::renderText(jsonlite::toJSON(
        list(go = input$go %||% 0L, via = input$rest_pin$via %||% "", state = input$rest_pin$state %||% ""),
        auto_unbox = TRUE
      ))
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- tip_names()$css
  hint <- sprintf(".%1$s:not(.%1$s-pin):not([hidden])", css)
  pinned_js <- sprintf("document.querySelectorAll('.%s-pin:not([hidden])').length", css)
  # Moves the pointer into the middle of the hint on show.
  rest_in_hint <- function() {
    spot <- page$centre(hint)
    page$mouse(spot[[1]], spot[[2]])
  }

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("pins on the hint's side, and a click on a control in it is kept", {
    page$hover("#rest")
    expect_true(page$wait_until(sprintf("document.querySelector('%s #go') !== null", hint)))
    before <- page$rect(hint)
    rest_in_hint()
    expect_true(page$wait_until(paste(pinned_js, "=== 1")))
    expect_true(page$wait_reported("state", "v === 'pinned'"))
    expect_identical(page$reported("via"), "command")
    expect_true(page$wait_until(sprintf("document.querySelector('.%s-pin #go') !== null", css)))
    # The engine places a pinned tip on the hint's side, at the same height; across, it may sit a little apart from the
    # hint, as a pin by the pin button does.
    after <- page$rect(sprintf(".%s-pin:not([hidden])", css))
    expect_lt(abs(after$top - before$top), 4)
    go <- page$centre(sprintf(".%s-pin #go", css))
    page$mouse(go[[1]], go[[2]], click = TRUE)
    expect_true(page$wait_reported("go", "v === 1"))
    expect_identical(page$evaluate(pinned_js), 1L)
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  })

  it("leaves a hint of words alone", {
    page$hover("#plain")
    rest_in_hint()
    # Nothing to wait for: the rest timer (250 ms) runs out with no pin.
    page$hold(0.6)
    expect_identical(page$evaluate(pinned_js), 0L)
  })

  it("does not pin while the pointer rests on a button in the corner", {
    page$hover("#rest")
    expect_true(page$wait_until(sprintf("document.querySelector('%s #go') !== null", hint)))
    spot <- page$centre(".hc-tip-handle")
    page$mouse(spot[[1]], spot[[2]])
    # Nothing to wait for: the rest timer (250 ms) runs out with no pin, which would put Close under the click.
    page$hold(0.6)
    expect_identical(page$evaluate(pinned_js), 0L)
    page$evaluate("window.Hovercraft.close(); 0")
    page$mouse(5, 5)
    expect_true(page$wait_closed())
  })

  it("does not replace a tip that is pinned already", {
    page$hover("#plain")
    page$click_now(".hc-tip-handle", until = paste(pinned_js, "=== 1"))
    page$hover("#rest")
    expect_true(page$wait_until(sprintf("document.querySelector('%s #go') !== null", hint)))
    rest_in_hint()
    # Nothing to wait for: the rest timer (250 ms) runs out with the first pin kept.
    page$hold(0.6)
    expect_identical(page$evaluate(pinned_js), 1L)
    expect_match(page$evaluate(sprintf("document.querySelector('.%s-pin:not([hidden])').textContent", css)), "Words")
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  })
})

# Pin on rest in a DT row tip (#258): a floating row tip that holds an output pins once the pointer rests in its hint;
# a row that opens in place does not, since its pin is drawn under the row, away from the pointer.
describe("A DT row tip that holds an output, with the pointer resting in its hint", {
  skip_if_not_installed("DT")
  scores <- data.frame(team = c("Owls", "Foxes", "Hares"), wins = c(7, 5, 2))
  app <- start_app(
    function(scores) {
      ui <- bslib::page_fluid(
        DT::DTOutput("float"),
        DT::DTOutput("inplace"),
        shiny::uiOutput("row_controls"),
        shiny::verbatimTextOutput("seen")
      )
      server <- function(input, output, session) {
        table <- function(id, to) {
          tip_table(
            DT::datatable(scores, rownames = FALSE, options = list(dom = "t")),
            rows = tip_spec(tip_template(tip_output("row_controls")), pin = TRUE, events = "pin", to = to),
            id = id
          )
        }
        output$float <- DT::renderDT(table("float", NULL))
        output$inplace <- DT::renderDT(table("inplace", "in_place"))
        output$row_controls <- shiny::renderUI(shiny::actionButton("row_go", "Go"))
        output$seen <- shiny::renderText(jsonlite::toJSON(
          list(go = input$row_go %||% 0L, via = input$float_pin$via %||% ""),
          auto_unbox = TRUE
        ))
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  page <- local_page(app$url, environment())
  css <- tip_names()$css
  hint <- sprintf(".%1$s:not(.%1$s-pin):not([hidden])", css)
  pins_js <- sprintf("document.querySelectorAll('.%s-pin:not([hidden])').length", css)
  dt_row <- function(id, n) sprintf("#%s tbody tr[data-hovercraft-tip-id=\"%s/row/%d\"]", id, id, n)
  rest_in_hint <- function() {
    spot <- page$centre(hint)
    page$mouse(spot[[1]], spot[[2]])
  }

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("pins a floating row tip, and a click on its control is kept", {
    page$hover_in_view(dt_row("float", 1))
    expect_true(page$wait_until(sprintf("document.querySelector('%s #row_go') !== null", hint)))
    rest_in_hint()
    expect_true(page$wait_until(paste(pins_js, "=== 1")))
    expect_true(page$wait_reported("via", "v === 'command'"))
    expect_true(page$wait_until(sprintf("document.querySelector('.%s-pin #row_go') !== null", css)))
    page$click_now(sprintf(".%s-pin #row_go", css))
    expect_true(page$wait_reported("go", "v === 1"))
    expect_identical(page$evaluate(pins_js), 1L)
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  })

  it("leaves the hint of a row that opens in place alone", {
    page$hover_in_view(dt_row("inplace", 1))
    expect_true(page$wait_until(sprintf("document.querySelector('%s #row_go') !== null", hint)))
    rest_in_hint()
    # Nothing to wait for: the rest timer (250 ms) runs out with no pin and no panel.
    page$hold(0.6)
    expect_identical(page$evaluate(pins_js), 0L)
    expect_identical(page$evaluate("document.querySelectorAll('[data-hovercraft-panel]').length"), 0L)
  })
})
