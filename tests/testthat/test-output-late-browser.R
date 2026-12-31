skip_if_no_browser()

# A tip that opens while its output is not in the page waits for it (#274): when the region draws the output, it moves
# into the open tip instead of being parked out of sight.
describe("an output that arrives after its tip opened", {
  app <- start_app(function() {
    ui <- shiny::fluidPage(
      tip_define(held = tip_template(tip_text("Held"), tip_output("answer"))),
      tip_on(shiny::actionButton("item", "Item"), template = "held", id = "item", pin = TRUE),
      shiny::uiOutput("region")
    )
    server <- function(input, output, session) {
      output$region <- shiny::renderUI(if ((input$toggle %||% 0L) %% 2 == 0) shiny::textOutput("answer"))
      output$answer <- shiny::renderText("The answer")
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- engine_names()$css
  pinned_here <- sprintf("document.getElementById('item').getAttribute('%s') === 'pin'", engine_attribute("open"))
  slot <- sprintf("document.querySelector('.%s-pin:not([hidden]) [data-hc-output=answer]')", css)
  # The region is cleared or drawn by the input, as a server would: a click on a button outside a pin would close it.
  toggle <- function(n) page$evaluate(sprintf("Shiny.setInputValue('toggle', %d, { priority: 'event' }); 0", n))

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
    expect_true(page$wait_until("document.getElementById('answer') !== null"))
  })

  it("moves the output into the pinned tip when its region draws it", {
    toggle(1L)
    expect_true(page$wait_until("document.getElementById('answer') === null"))
    expect_true(page$evaluate("window.Hovercraft.pin(document.getElementById('item'), { by: 'reader', via: 'key' })"))
    expect_true(page$wait_until(pinned_here))
    expect_true(page$wait_until(sprintf("%s?.dataset.state === 'empty'", slot)))
    toggle(2L)
    expect_true(page$wait_until(sprintf("%s?.querySelector('#answer')?.textContent === 'The answer'", slot)))
    expect_true(page$wait_until(sprintf("%s?.dataset.state === 'ready'", slot)))
    expect_identical(page$evaluate("document.querySelectorAll('[id=\"answer\"]').length"), 1L)
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
    # Closed, the tip parks the output (keep_alive = TRUE): out of sight, and still the only one.
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s-output-park #answer') !== null",
      sub("-tip$", "", css)
    )))
    expect_identical(page$evaluate("document.querySelectorAll('[id=\"answer\"]').length"), 1L)
  })
})
