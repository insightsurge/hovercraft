skip_if_no_browser(c("DT", "reactable"))

# An output in a row's tip waits for the tip to open (#241). A table placed in the page's UI is drawn when the page
# loads, before Shiny binds its outputs, so the outputs its tips hold are parked out of sight first and the server does
# not compute them until a tip opens. (A table drawn by `renderDT()` or `renderReactable()` reaches the page after
# Shiny's first bind: each such output runs once when the page loads, which no script of the table can prevent.)
park_app <- function(kind, to, env = parent.frame()) {
  start_app(
    function(kind, to) {
      teams <- data.frame(team = c("Owls", "Foxes"))
      widget <- if (kind == "dt") {
        DT::datatable(teams, rownames = FALSE, options = list(dom = "t"))
      } else {
        reactable::reactable(teams)
      }
      ui <- bslib::page_fluid(
        use_hovercraft(),
        # The page counts the server's runs of the tip's output, as the server reports them, and keeps the order in
        # which the output was parked, bound by Shiny and Shiny connected.
        htmltools::tags$script(htmltools::HTML(
          "window.runs = 0; window.order = [];
          new MutationObserver(() => {
            if (!order.includes('parked') && document.querySelector('[hidden] #detail')) order.push('parked');
          }).observe(document.documentElement, { childList: true, subtree: true });
          $(document).on('shiny:bound', (e) => { if (e.target.id === 'detail') order.push('bound'); });
          $(document).on('shiny:connected', () => {
            order.push('connected');
            Shiny.addCustomMessageHandler('runs', (n) => { window.runs = n; });
          });"
        )),
        tip_table(
          widget,
          rows = tip_spec("{{ team }}", pin = TRUE, to = to, more = tip_template(tip_output("detail"))),
          id = "teams"
        ),
        shiny::textOutput("detail"),
        # An output on show, which Shiny computes in its first flush, as it would the tip's output if that were on show.
        shiny::textOutput("first")
      )
      server <- function(input, output, session) {
        runs <- 0
        output$first <- shiny::renderText("First flush")
        output$detail <- shiny::renderText({
          runs <<- runs + 1
          session$sendCustomMessage("runs", runs)
          "Card detail"
        })
      }
      shiny::shinyApp(ui, server)
    },
    env = env,
    kind = kind,
    to = to
  )
}

# Each widget, with the row's pinned tip floating (`to = NULL`) and as a card under the row (`to = "in_place"`).
cases <- expand.grid(kind = c("dt", "reactable"), to = c("float", "in_place"), stringsAsFactors = FALSE)
for (case in seq_len(nrow(cases))) {
  kind <- cases$kind[[case]]
  to <- cases$to[[case]]
  describe(paste("a row's tip output in a", kind, "table placed in the UI, opened", to), {
    app <- park_app(kind, if (to == "in_place") "in_place")
    page <- local_page(app$url, environment())
    row <- "[data-hovercraft-tip-id=\"teams/row/1\"]"

    it("starts", {
      expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
      expect_true(page$wait_connected())
      expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", row)))
    })

    it("parks the output before Shiny binds it, and computes it once its tip opens, not before", {
      # Shiny's first flush has drawn the output on show: the tip's output, had it run then, has reported it too.
      expect_true(page$wait_until("document.getElementById('first')?.textContent === 'First flush'"))
      expect_identical(unlist(page$evaluate("window.order")), c("parked", "bound", "connected"))
      expect_identical(page$evaluate("window.runs"), 0L)
      page$pin_key(row)
      expect_true(page$wait_pinned())
      page$press("m", until = "window.runs === 1")
      expect_true(page$wait_until("document.querySelector('.hc-output #detail')?.textContent === 'Card detail'"))
      # Nothing else runs it: the page is quiet and Shiny idle, and the count has not moved.
      page$settle()
      expect_identical(page$evaluate("window.runs"), 1L)
      if (to == "in_place") expect_true(page$evaluate("!!document.querySelector('[data-hovercraft-panel] #detail')"))
    })

    it("has no console error", {
      expect_identical(page$problems(), character())
    })
  })
}
