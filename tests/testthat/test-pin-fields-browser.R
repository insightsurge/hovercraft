skip_if_no_browser()

# Escape in a field of a pinned tip is the field's first (#235): the tip stays, and a second Escape closes it. A widget
# with its list open already keeps that Escape for itself. Escape with the focus anywhere else in the tip closes it at
# once.
describe("Escape in a field of a pinned tip", {
  app <- start_app(function() {
    ui <- bslib::page_fluid(
      htmltools::tags$div(
        style = "padding: 40px 20px",
        tip_on(
          htmltools::tags$div("Item", id = "item", tabindex = "0", class = "p-2 border", style = "width: 12rem"),
          "Item tip",
          id = "item_tip",
          pin = TRUE,
          more = tip_template(tip_output("form"))
        )
      ),
      shiny::uiOutput("form")
    )
    server <- function(input, output, session) {
      output$form <- shiny::renderUI(shiny::tagList(
        shiny::textInput("t", "Text"),
        shiny::selectizeInput("s", "Pick", c("a", "b", "c")),
        shiny::actionButton("go", "Go")
      ))
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- tip_names()$css
  pinned_js <- sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)
  # Pins the item with the pin key and opens its long form with the M key, then waits until the form is in the tip.
  open_form <- function() {
    page$pin_key("#item")
    expect_true(page$wait_pinned())
    page$press(
      "m",
      until = sprintf(
        "document.querySelector('.%s-pin [data-hc-output=form]')?.dataset.state === 'ready' && document.querySelector('.%s-pin #t') !== null",
        css,
        css
      )
    )
  }

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("keeps the tip on the first Escape in a text field, and closes it on the second", {
    open_form()
    page$evaluate("document.getElementById('t').focus(); 0")
    expect_true(page$wait_until("document.activeElement?.id === 't'"))
    # The first Escape must change nothing: hold for the engine's delay, then the tip is still pinned.
    page$press("Escape", wait = 0.6)
    expect_true(page$evaluate(pinned_js))
    page$press("Escape", until = sprintf("!(%s)", pinned_js))
  })

  it("keeps the tip on the first Escape in a selectize whose list is closed, and closes it on the second", {
    open_form()
    list_js <- "(() => { const d = document.querySelector('#s + .selectize-control .selectize-dropdown'); return !!d && getComputedStyle(d).display !== 'none'; })()"
    # selectize opens its list when its field takes the focus; a pick with Enter closes it and keeps the focus there.
    page$evaluate("document.getElementById('s-selectized').focus(); 0")
    expect_true(page$wait_until(list_js))
    page$type("b")
    page$press("Enter", until = sprintf("!%s && document.getElementById('s').value === 'b'", list_js))
    # The first Escape must change nothing: hold for the engine's delay, then the tip is still pinned.
    page$press("Escape", wait = 0.6)
    expect_true(page$evaluate(pinned_js))
    page$press("Escape", until = sprintf("!(%s)", pinned_js))
  })

  it("closes the tip at once on Escape with the focus on a button in it", {
    open_form()
    page$evaluate("document.getElementById('go').focus(); 0")
    expect_true(page$wait_until("document.activeElement?.id === 'go'"))
    page$press("Escape", until = sprintf("!(%s)", pinned_js))
  })
})
