skip_if_no_browser()

# Escape in a field of a pinned tip is the field's first (#235): the tip stays, and a second Escape closes it. A widget
# with its list open already keeps that Escape for itself. Escape with the focus anywhere else in the tip closes it at
# once.
describe("Escape in a field of a pinned tip", {
  page <- local_app(function() {
    ui <- bslib::page_fluid(
      htmltools::tags$div(
        style = "padding: 40px 20px",
        tip_on(
          focusable("Item", "item"),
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
  css <- engine_names()$css
  pinned_js <- sprintf("document.querySelector('.%s-pin:not([hidden])') !== null", css)
  # Pins the item with the pin key and opens its long form with the M key, then waits until the form is in the tip.
  open_form <- function() {
    page$pin_key("#item")
    page$wait_pinned()
    page$press(
      "m",
      until = sprintf(
        "document.querySelector('.%s-pin [data-hc-output=form]')?.dataset.state === 'ready' && document.querySelector('.%s-pin #t') !== null",
        css,
        css
      )
    )
  }

  it("keeps the tip on the first Escape in a text field, and closes it on the second", {
    open_form()
    page$focus("#t")
    page$wait_until("document.activeElement?.id === 't'")
    # The first Escape must change nothing: hold for the engine's delay, then the tip is still pinned.
    page$press("Escape", wait = 0.6)
    expect_true(page$evaluate(pinned_js))
    page$press("Escape", until = sprintf("!(%s)", pinned_js))
  })

  it("keeps the tip on the first Escape in a selectize whose list is closed, and closes it on the second", {
    open_form()
    list_js <- "(() => { const d = document.querySelector('#s + .selectize-control .selectize-dropdown'); return !!d && getComputedStyle(d).display !== 'none'; })()"
    # selectize opens its list when its field takes the focus; a pick with Enter closes it and keeps the focus there.
    page$focus("#s-selectized")
    page$wait_until(list_js)
    page$type("b")
    page$press("Enter", until = sprintf("!%s && document.getElementById('s').value === 'b'", list_js))
    # The first Escape must change nothing: hold for the engine's delay, then the tip is still pinned.
    page$press("Escape", wait = 0.6)
    expect_true(page$evaluate(pinned_js))
    page$press("Escape", until = sprintf("!(%s)", pinned_js))
  })

  it("closes the tip at once on Escape with the focus on a button in it", {
    open_form()
    page$focus("#go")
    page$wait_until("document.activeElement?.id === 'go'")
    page$press("Escape", until = sprintf("!(%s)", pinned_js))
  })
})

# Tab in a pinned tip (#237) visits every form field, not only its buttons and links: from Close it goes through the
# fields of a Shiny form in page order, and Shift+Tab comes back the same way. Both in a long form opened on a pin and in
# a short form that held the output in its hint before the pin. A table row's card is covered below.
describe("Tab through the form fields of a pinned tip", {
  page <- local_app(function() {
    form <- function(p, select = TRUE, more = FALSE) {
      htmltools::tagList(
        shiny::textInput(paste0(p, "a"), "A"),
        if (select) shiny::selectInput(paste0(p, "b"), "B", c("x", "y")),
        shiny::checkboxInput(paste0(p, "c"), "C"),
        if (more) shiny::radioButtons(paste0(p, "r"), "R", c("one", "two", "three")),
        if (more) shiny::sliderInput(paste0(p, "s"), "S", min = 0, max = 10, value = 5),
        if (more) shiny::dateInput(paste0(p, "d"), "D", value = "2026-01-15"),
        shiny::actionButton(paste0(p, "go"), "Go")
      )
    }
    ui <- shiny::fluidPage(
      use_hovercraft(),
      tip_on(
        shiny::actionButton("item", "Item"),
        "Item",
        id = "item_tip",
        pin = TRUE,
        more = tip_template(tip_output("form"))
      ),
      tip_on(
        shiny::actionButton("plain", "Plain"),
        "Plain",
        id = "plain_tip",
        pin = TRUE,
        more = tip_template(tip_output("plain_form"))
      ),
      tip_on(
        shiny::actionButton("two", "Two"),
        template = tip_template(tip_title("Two"), tip_output("short_form")),
        id = "two_tip",
        pin = TRUE
      ),
      shiny::uiOutput("form"),
      shiny::uiOutput("plain_form"),
      shiny::uiOutput("short_form")
    )
    server <- function(input, output, session) {
      output$form <- shiny::renderUI(form("f_"))
      output$plain_form <- shiny::renderUI(form("p_", select = FALSE, more = TRUE))
      output$short_form <- shiny::renderUI(form("s_"))
    }
    shiny::shinyApp(ui, server)
  })
  css <- engine_names()$css
  # The focused element's name: its id, the id of the Shiny input it belongs to (a radio, a slider's handle, a date
  # field), or the engine's class for its own buttons.
  focused <- "(() => { const e = document.activeElement; const c = e.closest('.shiny-input-container'); return e.id || (c && (c.id || c.querySelector('input[id]')?.id)) || [...e.classList].at(-1) || e.tagName; })()"
  # Presses Tab (or Shift+Tab) `n` times and gives the name of each element it reaches.
  tab <- function(n, shift = FALSE) {
    vapply(
      seq_len(n),
      function(i) {
        page$evaluate("window.hcFrom = document.activeElement; 0")
        page$press("Tab", shift = shift, until = "document.activeElement !== window.hcFrom")
        page$evaluate(focused)
      },
      character(1)
    )
  }
  # Focuses the tip's Close button, once the form is drawn in the pinned tip.
  from_close <- function(field) {
    page$wait_for(sprintf("%s #%s", pin_css(), field))
    page$focus(sprintf("%s .%s-close", pin_css(), css))
    page$wait_until(sprintf("document.activeElement?.classList.contains('%s-close')", css))
  }
  # Pins `item` by the P key, opens its long form by M, then tabs from Close through `fields` and back.
  long_form <- function(item, fields) {
    page$pin_key(paste0("#", item))
    page$wait_pinned()
    page$press("m", wait = 0)
    from_close(fields[[1]])
    forth <- tab(length(fields))
    expect_identical(forth, fields, label = paste("Tab reached", toString(forth)))
    page$focus(sprintf("#%s", fields[[length(fields)]]))
    back <- tab(length(fields), shift = TRUE)
    expect_identical(
      back,
      c(rev(fields)[-1], paste0(css, "-close")),
      label = paste("Shift+Tab reached", toString(back))
    )
    page$close_all()
  }

  it("visits every field of a long form opened on the pin, in order, and Shift+Tab comes back", {
    long_form("plain", c("p_a", "p_c", "p_r", "p_s", "p_d", "p_go"))
  })

  it("visits a selectize in a long form opened on the pin", {
    long_form("item", c("f_a", "f_b-selectized", "f_c", "f_go"))
  })

  it("visits every field of a short form that showed in the hint before the pin, and Shift+Tab comes back", {
    page$hover("#two")
    page$wait_for(hint_css("#s_a"))
    page$press("p", wait = 0)
    page$wait_pinned()
    from_close("s_a")
    fields <- c("s_a", "s_b-selectized", "s_c", "s_go")
    forth <- tab(4)
    expect_identical(forth, fields, label = paste("Tab reached", toString(forth)))
    back <- tab(4, shift = TRUE)
    expect_identical(
      back,
      c(rev(fields)[-1], paste0(css, "-close")),
      label = paste("Shift+Tab reached", toString(back))
    )
    page$close_all()
  })
})

# The card a table row's pin is drawn as (`to = "in_place"`) holds a long form, and Tab and Shift+Tab reach every field of it,
# as they do in a floating tip (#237).
describe("Tab through the form fields of a row's card", {
  skip_if_not_installed("DT")
  page <- local_app(function() {
    scores <- team_scores(2)
    ui <- shiny::fluidPage(use_hovercraft(), DT::DTOutput("dt"), shiny::uiOutput("form"))
    server <- function(input, output, session) {
      output$dt <- DT::renderDT(
        tip_table(
          DT::datatable(scores, rownames = FALSE, options = list(dom = "t")),
          rows = tip_spec(
            "{{ team }}",
            pin = TRUE,
            to = "in_place",
            more = tip_more(tip_template(tip_output("form")), on = "button")
          ),
          id = "dt"
        ),
        server = FALSE
      )
      output$form <- shiny::renderUI(htmltools::tagList(
        shiny::textInput("g_a", "A"),
        shiny::selectInput("g_b", "B", c("x", "y")),
        shiny::checkboxInput("g_c", "C"),
        shiny::actionButton("g_go", "Go")
      ))
    }
    shiny::shinyApp(ui, server)
  })
  css <- engine_names()$css
  card <- "[data-hc-panel] .hc-tip"
  focused <- paste0(
    "(() => { const e = document.activeElement; const c = e.closest('.shiny-input-container');",
    " return e.id || (c && (c.id || c.querySelector('[id]')?.id)) || [...e.classList].join(' '); })()"
  )
  tab <- function(n, shift = FALSE) {
    vapply(
      seq_len(n),
      function(i) {
        page$evaluate("window.hcFrom = document.activeElement; 0")
        page$press("Tab", shift = shift, until = "document.activeElement !== window.hcFrom")
        page$evaluate(focused)
      },
      character(1)
    )
  }

  it("visits every field of a long form opened in the card, and Shift+Tab comes back", {
    row <- "#dt tbody tr:nth-child(2)"
    page$wait_until(sprintf("document.querySelector('%s')?.hasAttribute('tabindex') === true", row))
    page$pin_key(row)
    page$wait_for(card)
    button <- "[data-hc-panel] .hc-more-strip-in button"
    page$wait_for(button)
    page$click_now(button)
    fields <- c("g_a", "g_b-selectized", "g_c", "g_go")
    page$wait_for(sprintf("%s #g_go", card))
    page$focus(sprintf("%s .%s-close", card, css))
    page$wait_until(sprintf("document.activeElement?.classList.contains('%s-close')", css))
    forth <- tab(length(fields))
    expect_identical(forth, fields, label = paste("Tab reached", toString(forth)))
    page$focus(sprintf("#%s", fields[[length(fields)]]))
    back <- tab(length(fields), shift = TRUE)
    expect_identical(
      back,
      c(rev(fields)[-1], paste("hc-tip-button", paste0(css, "-close"))),
      label = paste("Shift+Tab reached", toString(back))
    )
  })
})
