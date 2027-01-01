skip_if_no_browser()

# The default `tip_more(pin = NULL)` (#258): More on the hint of a tip whose long form holds a Shiny output pins the
# tip, so a click on the output's controls does not close it. A long form of words alone does not pin.
describe("More on a hint whose long form holds an output", {
  page <- local_app(function() {
    item <- function(id) {
      focusable(id, id)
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
  css <- engine_names()$css
  pinned_js <- sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)
  hint_more <- ".hc-more-strip-hint button"

  it("pins the tip, and a click on a control in the long form keeps it", {
    page$hover("#live")
    page$wait_for(hint_more)
    page$click_now(hint_more, until = pinned_js)
    page$wait_until(sprintf(
      "document.querySelector('.%s-pin [data-hc-output=controls]')?.dataset.state === 'ready' && document.querySelector('.%s-pin #go') !== null",
      css,
      css
    ))
    page$click_now("#go")
    page$wait_reported("go", "v === 1")
    expect_true(page$evaluate(pinned_js))
    page$close_all()
    page$wait_unpinned()
  })

  it("opens a long form of words in the hint without pinning it", {
    page$hover("#words")
    page$wait_for(hint_more)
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
  page <- local_app(function() {
    item <- function(id) {
      focusable(id, id)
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
  css <- engine_names()$css
  pinned_js <- sprintf("document.querySelectorAll('.%s-pin:not([hidden])').length", css)

  it("pins on the hint's side, and a click on a control in it is kept", {
    page$hover("#rest")
    page$wait_for(sprintf("%s #go", hint_css()))
    before <- page$rect(hint_css())
    page$point_at(hint_css())
    page$wait_until(paste(pinned_js, "=== 1"))
    page$wait_reported("state", "v === 'pinned'")
    expect_identical(page$reported("via"), "command")
    page$wait_for(sprintf(".%s-pin #go", css))
    # The engine places a pinned tip on the hint's side, at the same height; across, it may sit a little apart from the
    # hint, as a pin by the pin button does.
    after <- page$rect(pin_css())
    expect_lt(abs(after$top - before$top), 4)
    go <- page$centre(sprintf(".%s-pin #go", css))
    page$mouse(go[[1]], go[[2]], click = TRUE)
    page$wait_reported("go", "v === 1")
    expect_identical(page$evaluate(pinned_js), 1L)
    page$close_all()
    page$wait_unpinned()
  })

  it("leaves a hint of words alone", {
    page$hover("#plain")
    page$point_at(hint_css())
    # Nothing to wait for: the rest timer (250 ms) runs out with no pin.
    page$hold(0.6)
    expect_identical(page$evaluate(pinned_js), 0L)
  })

  it("does not pin while the pointer rests on a button in the corner", {
    page$hover("#rest")
    page$wait_for(sprintf("%s #go", hint_css()))
    spot <- page$centre(".hc-tip-handle")
    page$mouse(spot[[1]], spot[[2]])
    # Nothing to wait for: the rest timer (250 ms) runs out with no pin, which would put Close under the click.
    page$hold(0.6)
    expect_identical(page$evaluate(pinned_js), 0L)
    page$close_all()
    page$mouse(5, 5)
    page$wait_closed()
  })

  it("does not replace a tip that is pinned already", {
    page$hover("#plain")
    page$click_now(".hc-tip-handle", until = paste(pinned_js, "=== 1"))
    page$hover("#rest")
    page$wait_for(sprintf("%s #go", hint_css()))
    page$point_at(hint_css())
    # Nothing to wait for: the rest timer (250 ms) runs out with the first pin kept.
    page$hold(0.6)
    expect_identical(page$evaluate(pinned_js), 1L)
    expect_match(page$text(pin_css()), "Words")
    page$close_all()
    page$wait_unpinned()
  })
})

# Pin on rest in a DT row tip (#258): a floating row tip that holds an output pins once the pointer rests in its hint;
# a row that opens in place does not, since its pin is drawn under the row, away from the pointer.
describe("A DT row tip that holds an output, with the pointer resting in its hint", {
  skip_if_not_installed("DT")
  scores <- team_scores(3)
  page <- local_app(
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
  css <- engine_names()$css
  pins_js <- sprintf("document.querySelectorAll('.%s-pin:not([hidden])').length", css)

  it("pins a floating row tip, and a click on its control is kept", {
    page$hover_in_view(row_css("float", 1))
    page$wait_for(sprintf("%s #row_go", hint_css()))
    page$point_at(hint_css())
    page$wait_until(paste(pins_js, "=== 1"))
    page$wait_reported("via", "v === 'command'")
    page$wait_for(sprintf(".%s-pin #row_go", css))
    page$click_now(sprintf(".%s-pin #row_go", css))
    page$wait_reported("go", "v === 1")
    expect_identical(page$evaluate(pins_js), 1L)
    page$close_all()
    page$wait_unpinned()
  })

  it("leaves the hint of a row that opens in place alone", {
    page$hover_in_view(row_css("inplace", 1))
    page$wait_for(sprintf("%s #row_go", hint_css()))
    page$point_at(hint_css())
    # Nothing to wait for: the rest timer (250 ms) runs out with no pin and no panel.
    page$hold(0.6)
    expect_identical(page$evaluate(pins_js), 0L)
    expect_identical(page$count("[data-hc-panel]"), 0L)
  })
})
