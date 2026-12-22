skip_if_no_browser()

# A widget's list moved to <body> shows above a floating pinned tip and takes a pick (#238). The selectize list opens
# under its field, over the rest of the long form, so without pin.css's rule the pinned tip covers it and a click there
# lands on the tip.
describe("a selectize list moved to <body> from a pinned tip", {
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
        shiny::selectizeInput("s", "Pick", c("a", "b", "c"), options = list(dropdownParent = "body")),
        # Grouped choices: a click on a group's header is not a pick, and reaches the page as a plain click.
        shiny::selectizeInput(
          "g",
          "Grouped",
          list(Fruit = c("apple", "pear")),
          options = list(dropdownParent = "body")
        ),
        # Room under the field, so the list opens over the pinned tip and not past its edge.
        htmltools::tags$div(style = "height: 240px", "Notes")
      ))
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- engine_names()$css
  list_js <- "(() => { const d = document.querySelector('body > .selectize-dropdown'); return !!d && getComputedStyle(d).display !== 'none'; })()"

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("shows the list above the pinned tip and takes a pick with the mouse", {
    page$pin_key("#item")
    expect_true(page$wait_pinned())
    page$press(
      "m",
      until = sprintf(
        "document.querySelector('.%s-pin [data-hc-output=form]')?.dataset.state === 'ready' && document.querySelector('.%s-pin #s') !== null",
        css,
        css
      )
    )
    page$evaluate("document.getElementById('s-selectized').focus(); 0")
    expect_true(page$wait_until(list_js))
    option <- "body > .selectize-dropdown .option[data-value=b]"
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", option)))
    at <- page$centre(option)
    # The option lies over the pinned tip, so the test measures the layer and not a list past the tip's edge.
    over_tip <- sprintf(
      "(() => { const r = document.querySelector('.%s-pin:not([hidden])').getBoundingClientRect(); return %f > r.left && %f < r.right && %f > r.top && %f < r.bottom; })()",
      css,
      at[[1]],
      at[[1]],
      at[[2]],
      at[[2]]
    )
    expect_true(page$evaluate(over_tip))
    on_top <- sprintf("document.elementFromPoint(%f, %f)?.closest('.selectize-dropdown') !== null", at[[1]], at[[2]])
    expect_true(page$evaluate(on_top))
    page$mouse(at[[1]], at[[2]], click = TRUE)
    expect_true(page$wait_until("document.getElementById('s').value === 'b'"))
    # The pick must leave the tip pinned: a click in the list is not a click outside the tip. Hold past the engine's
    # close on an outside click, which no signal reports when it does not happen.
    page$hold(0.7)
    expect_true(page$evaluate(sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)))
  })

  it("keeps the tip pinned on a click in the list that is not a pick", {
    pinned <- sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)
    expect_true(page$wait_until(pinned))
    page$evaluate("document.getElementById('g-selectized').focus(); 0")
    header <- "body > .selectize-dropdown .optgroup-header"
    shown <- sprintf(
      "(() => { const h = document.querySelector('%s'); return !!h && getComputedStyle(h.closest('.selectize-dropdown')).display !== 'none'; })()",
      header
    )
    expect_true(page$wait_until(shown))
    at <- page$centre(header)
    page$mouse(at[[1]], at[[2]], click = TRUE)
    # The engine closes a pinned tip on a click outside it at once, with no signal when it does not: hold, then look.
    page$hold(0.7)
    expect_true(page$evaluate(pinned))
  })

  it("puts the lists back in the page's layer once no tip is pinned", {
    pinned <- sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)
    page$click_now(sprintf(".%s-pin:not([hidden]) .%s-close", css, css), until = sprintf("!(%s)", pinned))
    # A closed pin stays in the page, hidden: only an open one lifts the lists.
    layer <- "getComputedStyle(document.querySelector('body > .selectize-dropdown')).zIndex"
    expect_true(page$wait_until(sprintf("%s !== '1104'", layer)))
  })
})
