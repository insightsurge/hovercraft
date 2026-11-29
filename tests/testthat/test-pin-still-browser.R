skip_if_no_browser("DT")

# A row tip pinned by More, with the pointer left on the button (#261): the hint leaves from under the pointer, which
# now rests over another row. That row's hint does not open over the new pin while the pointer stays; once the pointer
# moves onto a row, its hint opens as usual.
describe("a row tip pinned under a pointer that stays", {
  teams <- data.frame(
    team = c("Owls", "Foxes", "Hares", "Bears", "Crows", "Moles"),
    wins = c(7, 5, 2, 1, 4, 3)
  )
  app <- start_app(
    function(teams) {
      ui <- bslib::page_fluid(
        htmltools::tags$div(style = "width: 24rem; padding-top: 20px", DT::DTOutput("teams")),
        shiny::verbatimTextOutput("seen")
      )
      server <- function(input, output, session) {
        output$teams <- DT::renderDT(tip_table(
          DT::datatable(teams, rownames = FALSE, options = list(dom = "t")),
          rows = tip_spec(
            "**{{ team }}**",
            placement = "bottom",
            pin = TRUE,
            more = tip_more("{{ wins }} wins this season, three of them at home.", pin = TRUE)
          ),
          id = "teams"
        ))
      }
      shiny::shinyApp(ui, server)
    },
    teams = teams
  )
  page <- local_page(app$url, environment())
  css <- tip_names()$css
  hint_js <- sprintf("document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])') !== null", css)
  row <- function(n) sprintf("#teams tbody tr[data-hovercraft-tip-id=\"teams/row/%d\"]", n)
  more <- ".hovercraft-more-strip-hint button"

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", row(6))))
  })

  it("opens no other row's hint while the pointer rests where More was", {
    page$hover(row(1))
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", more)))
    at <- page$centre(more)
    # The button lies over a row below the pinned one: the case this guards.
    under <- page$evaluate(sprintf(
      paste0(
        "document.elementsFromPoint(%f, %f).map((e) => e.closest('tr[data-hovercraft-tip-id]'))",
        ".find(Boolean)?.getAttribute('data-hovercraft-tip-id') ?? ''"
      ),
      at[[1]],
      at[[2]]
    ))
    expect_match(under, "^teams/row/[2-6]$")
    page$mouse(at[[1]], at[[2]])
    page$mouse(at[[1]], at[[2]], click = TRUE)
    expect_true(page$wait_pinned())
    # Nothing to wait for: the engine's open delay (300 ms) runs out with no hint for the row under the pointer.
    page$hold(1)
    expect_false(page$evaluate(hint_js))
  })

  it("opens a row's hint once the pointer moves onto it", {
    page$hover(row(5))
    expect_true(page$evaluate(hint_js))
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  })
})
