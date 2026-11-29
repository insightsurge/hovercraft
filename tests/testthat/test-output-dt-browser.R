skip_if_no_browser("DT")

# A DT table in a pinned floating tip, at a window wider than Bootstrap's `md` break (#259): DT's search box and pager
# stay inside the tip, the tip does not scroll sideways, headers keep their words, and a `scrollX` table scrolls.
describe("a DT table in a floating tip", {
  app <- start_app(function() {
    item <- function(id) {
      htmltools::tags$div(id, id = id, tabindex = "0", class = "p-2 border", style = "width: 10rem")
    }
    ui <- bslib::page_fluid(
      htmltools::tags$div(
        style = "padding: 40px 20px; display: flex; gap: 40px",
        tip_on(item("paged"), template = tip_template(tip_output("paged_table")), id = "paged", pin = TRUE),
        tip_on(item("wide"), template = tip_template(tip_output("wide_table")), id = "wide", pin = TRUE)
      ),
      DT::DTOutput("paged_table"),
      DT::DTOutput("wide_table")
    )
    server <- function(input, output, session) {
      # Three columns that fit the tip, and eleven pages, so the pager is long.
      teams <- data.frame(team = paste("Team", 1:33), wins = 1:33, losses = 33:1)
      output$paged_table <- DT::renderDT(DT::datatable(teams, rownames = FALSE, options = list(pageLength = 3)))
      output$wide_table <- DT::renderDT(DT::datatable(mtcars, options = list(pageLength = 3, scrollX = TRUE)))
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- tip_names()$css
  pin <- sprintf(".%s-pin:not([hidden])", css)
  # Pins the item's tip with its pin button and waits until DT has drawn its rows in it.
  pin_with_table <- function(id) {
    page$hover(paste0("#", id))
    page$click_now(".hovercraft-pin-strip-pin", until = sprintf("document.querySelector('%s') !== null", pin))
    expect_true(page$wait_until(sprintf("document.querySelector('%s table.dataTable tbody tr td') !== null", pin)))
    page$settle()
  }
  close_pin <- function() {
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  }
  # Each part's box, as left, top, right, bottom.
  box <- function(selector) {
    page$evaluate(sprintf(
      "(() => { const r = document.querySelector(%s).getBoundingClientRect(); return [r.left, r.top, r.right, r.bottom]; })()",
      jsonlite::toJSON(paste(pin, selector), auto_unbox = TRUE)
    ))
  }

  it("starts", {
    expect_true(app$proc$is_alive(), info = paste(app$proc$read_error(), collapse = "\n"))
    expect_true(page$wait_connected())
  })

  it("keeps the search box, the pager and the table inside the tip", {
    pin_with_table("paged")
    tip <- unlist(page$evaluate(sprintf(
      "(() => { const p = document.querySelector('%s'); const r = p.getBoundingClientRect(); return [r.left, r.right]; })()",
      pin
    )))
    search <- unlist(box(".dataTables_filter input"))
    pager <- unlist(box(".dataTables_paginate"))
    info <- unlist(box(".dataTables_info"))
    expect_lte(search[[3]], tip[[2]])
    expect_gte(pager[[1]], tip[[1]])
    expect_lte(pager[[3]], tip[[2]])
    # The pager does not run over the info line: below it, or beside it.
    expect_true(pager[[2]] >= info[[4]] - 1 || pager[[1]] >= info[[3]] - 1)
    expect_true(page$evaluate(sprintf(
      "(() => { const p = document.querySelector('%s'); return p.scrollWidth <= p.clientWidth + 1; })()",
      pin
    )))
    close_pin()
  })

  it("lets a scrollX table scroll sideways, with columns wider than a letter and headers on one line", {
    pin_with_table("wide")
    scroll <- page$evaluate(sprintf(
      "(() => { const b = document.querySelector('%s .dataTables_scrollBody'); return [b.clientWidth, b.scrollWidth]; })()",
      pin
    ))
    expect_gt(scroll[[2]], scroll[[1]])
    cell <- unlist(box(".dataTables_scrollBody tbody tr td:nth-child(2)"))
    expect_gt(cell[[3]] - cell[[1]], 30)
    lines <- page$evaluate(sprintf(
      paste0(
        "[...document.querySelectorAll('%s .dataTables_scrollHead thead th')].map((th) => {",
        " const r = document.createRange(); r.selectNodeContents(th);",
        " return new Set([...r.getClientRects()].map((x) => Math.round(x.top))).size; })"
      ),
      pin
    ))
    expect_true(all(unlist(lines) <= 1L))
    close_pin()
  })
})
