skip_if_no_browser(c("DT", "reactable"))

# A row's long form opens on hover or pin. The engine reads it from the nearest tagged ancestor, so a cell with a tip of
# its own must say it has no long form, or it shows its row's (on hover) or warns that it cannot pin (on pin).
warnings_of <- function(page, pattern) grep(pattern, page$warnings(), value = TRUE)

describe("a tip_table() cell next to a row with a long form", {
  cell_page <- function(on, env) {
    page <- local_app(
      function(on) {
        scores <- team_scores(2)
        ui <- shiny::fluidPage(hovercraft::use_hovercraft(), DT::DTOutput("dt"))
        server <- function(input, output, session) {
          output$dt <- DT::renderDT(hovercraft::tip_table(
            DT::datatable(scores, rownames = FALSE),
            rows = hovercraft::tip_spec(
              "Row {{ team }}",
              pin = identical(on, "pin"),
              more = hovercraft::tip_more("LONG of {{ team }}", on = on)
            ),
            cells = c(wins = "Cell {{ wins }}"),
            id = "scores"
          ))
        }
        shiny::shinyApp(ui, server)
      },
      on = on,
      page = list(warnings = TRUE),
      env = env
    )
    page$wait_for("#dt tbody tr[<attr:id>]")
    page$settle()
    page
  }

  for (on in c("hover", "pin")) {
    it(paste("shows only its own tip, with the long form opening on", on), {
      page <- cell_page(on, environment())
      expect_identical(page$hover("#dt tbody tr:first-child td:nth-child(2)"), "Cell 7")
      expect_identical(warnings_of(page, "can pin"), character())
      expect_identical(page$problems(), character())
    })
  }

  it("leaves the row's own long form alone", {
    page <- cell_page("hover", environment())
    expect_identical(page$hover("#dt tbody tr:first-child td:nth-child(1)"), "Row OwlsLONG of Owls")
    expect_identical(page$problems(), character())
  })

  # A cell with a long form of its own behind the More button: the button's long form takes the place of the guard while
  # it is open, and the guard must come back when it closes, or the next hover shows the row's long form.
  for (on in c("hover", "pin")) {
    it(paste("keeps its own tip when its own long form opens and closes, under a row that opens on", on), {
      page <- local_app(
        function(on) {
          scores <- team_scores(2)
          ui <- shiny::fluidPage(hovercraft::use_hovercraft(), DT::DTOutput("dt"))
          server <- function(input, output, session) {
            output$dt <- DT::renderDT(hovercraft::tip_table(
              DT::datatable(scores, rownames = FALSE),
              rows = hovercraft::tip_spec(
                "Row {{ team }}",
                pin = identical(on, "pin"),
                more = hovercraft::tip_more("LONGROW {{ team }}", on = on)
              ),
              cells = list(wins = hovercraft::tip_spec("Cell {{ wins }}", more = hovercraft::tip_more("CELLMORE"))),
              id = "scores"
            ))
          }
          shiny::shinyApp(ui, server)
        },
        on = on,
        page = list(warnings = TRUE)
      )
      page$wait_for("#dt tbody tr[<attr:id>]")
      page$settle()
      cell <- "#dt tbody tr:first-child td:nth-child(2)"
      button <- ".hc-more-strip-button"
      own_tip_only <- function() {
        got <- page$hover(cell)
        expect_match(got, "^Cell 7", all = FALSE)
        expect_no_match(got, "LONGROW")
      }
      own_tip_only()
      # The pointer leaves and comes back: a hint that closes puts its item back to the short form.
      own_tip_only()
      # More, then Less, then back again.
      page$hover(cell)
      # The button moves when the tip grows, so its place is read at each press.
      press <- function() {
        at <- page$read(sprintf(
          "(() => { const r = document.querySelector('%s').getBoundingClientRect(); return [(r.left + r.right) / 2, (r.top + r.bottom) / 2]; })()",
          button
        ))
        page$mouse(at[[1]], at[[2]], click = TRUE)
      }
      press()
      page$settle()
      page$wait_attr(button, "aria-expanded", "true")
      expect_match(
        paste(page$shown(), collapse = " "),
        "CELLMORE"
      )
      press()
      page$wait_attr(button, "aria-expanded", "false")
      page$settle()
      own_tip_only()
      expect_identical(page$problems(), character())
      expect_identical(warnings_of(page, "can pin"), character())
    })
  }
})

# The same guard on reactable, which marks its rows and cells from the classes R gives them.
describe("a tip_table() cell next to a row with a long form, on a reactable table", {
  cell_page <- function(on, env) {
    scores <- team_scores(2)
    widget <- tip_table(
      reactable::reactable(scores),
      rows = tip_spec("Row {{ team }}", pin = identical(on, "pin"), more = tip_more("LONG of {{ team }}", on = on)),
      cells = c(wins = "Cell {{ wins }}"),
      id = "scores"
    )
    dir <- withr::local_tempdir(.local_envir = env)
    file <- file.path(dir, "page.html")
    htmltools::save_html(widget, file, libdir = "lib")
    page <- local_page(file, env, warnings = TRUE)
    page$wait_for(".rt-tbody [role=row][<attr:id>]")
    page$settle()
    page
  }
  first_row <- ".rt-tbody .rt-tr-group:first-child [role=cell]"

  for (on in c("hover", "pin")) {
    it(paste("shows only its own tip, with the long form opening on", on), {
      page <- cell_page(on, environment())
      expect_identical(page$hover(paste0(first_row, ":nth-child(2)")), "Cell 7")
      expect_identical(warnings_of(page, "can pin"), character())
      expect_identical(page$problems(), character())
    })
  }

  it("leaves the row's own long form alone", {
    page <- cell_page("hover", environment())
    expect_identical(page$hover(paste0(first_row, ":nth-child(1)")), "Row OwlsLONG of Owls")
    expect_identical(page$problems(), character())
  })
})
