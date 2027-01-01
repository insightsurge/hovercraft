skip_if_no_browser(c("DT", "reactable"))

# tip_spec(pin = TRUE, events = ) for the rows in a running Shiny app: the pin handle in a row's tip, the pin key, the
# Shiny inputs of the table, and what happens to a pinned row when the table sorts, pages, is given new data or is drawn again.
describe("tip_spec(pin = TRUE) for the rows in a Shiny app", {
  scores <- team_scores(
    6,
    note = c("Top", NA, "Late", "Best", NA, "New"),
    sql = c("SELECT 1;", "SELECT 2;", "SELECT 3;", "SELECT 4;", "SELECT 5;", "SELECT 6;")
  )
  page <- local_app(
    function(scores) {
      pinned <- function(widget, id) {
        tip_table(
          widget,
          rows = tip_spec(
            "**{{ team }}**: {{ wins | number:0 }} wins",
            pin = TRUE,
            events = c("hint", "pin", "copy")
          ),
          cells = c(note = "Note: {{ note }}"),
          id = id
        )
      }
      ui <- bslib::page_fluid(
        shiny::actionButton("rerender", "Draw again"),
        shiny::actionButton("fresh", "Reactable new data"),
        shiny::actionButton("replace", "DT new data"),
        DT::DTOutput("dtc"),
        DT::DTOutput("dts"),
        DT::DTOutput("dtq"),
        reactable::reactableOutput("rt"),
        DT::DTOutput("m-dt"),
        shiny::textOutput("m-seen_in"),
        shiny::verbatimTextOutput("seen")
      )
      server <- function(input, output, session) {
        output$dtc <- DT::renderDT(
          {
            input$rerender
            pinned(DT::datatable(scores[1:3], rownames = FALSE, options = list(pageLength = 3)), "dtc")
          },
          server = FALSE
        )
        output$dts <- DT::renderDT({
          pinned(DT::datatable(scores[1:3], rownames = FALSE, options = list(pageLength = 2)), "dts")
        })
        output$dtq <- DT::renderDT(
          {
            tip_table(
              DT::datatable(scores, rownames = FALSE, options = list(pageLength = 2)),
              rows = tip_spec(
                tip_template(tip_title("{{ team }}"), tip_text("Query used"), tip_code("sql", copy = TRUE)),
                more = tip_more("{{ wins }} wins this season", on = "pin"),
                pin = TRUE,
                events = c("pin", "copy")
              ),
              id = "dtq"
            )
          },
          server = FALSE
        )
        data <- shiny::reactiveVal(scores[1:3])
        output$rt <- reactable::renderReactable({
          pinned(
            reactable::reactable(
              data(),
              defaultPageSize = 3,
              selection = "single",
              onClick = "select",
              searchable = TRUE
            ),
            "rt"
          )
        })
        shiny::observeEvent(input$page_to, reactable::updateReactable("rt", page = input$page_to))
        shiny::observeEvent(input$fresh, reactable::updateReactable("rt", data = scores[c(4, 5, 6, 1), 1:3]))
        proxy <- DT::dataTableProxy("dts")
        shiny::observeEvent(input$replace, DT::replaceData(proxy, scores[c(4, 5, 6), 1:3], rownames = FALSE))
        shiny::moduleServer("m", function(input, output, session) {
          output$dt <- DT::renderDT(
            {
              pinned(DT::datatable(scores[1:3], rownames = FALSE), "tips")
            },
            server = FALSE
          )
          # The module's own input name: the plain id the table was given, without the module's prefix.
          output$seen_in <- shiny::renderText(paste("inside:", input$tips_pin$state))
        })
        output$seen <- seen_inputs(input, "_(pin|copy)$", function(x) x$state %||% x$field)
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores
  )
  css <- engine_names()$css
  strip <- ".hc-tip-handle"
  seen <- function() jsonlite::fromJSON(page$text("#seen"))
  # Opens the row's hint with the pointer, then presses the handle in the hint's corner with the mouse.
  pin_by_handle <- function(row) {
    page$scroll_to(row)
    page$hover(row)
    page$wait_pin_button()
    page$click_at(strip)
    page$wait_pinned()
  }
  # Presses an action button's input from the page without a click: a click would close a pin as a click away.
  poke <- function(id, value = "Date.now()") {
    page$evaluate(sprintf("Shiny.setInputValue('%s', %s, { priority: 'event' })", id, value))
  }
  rows_dt <- function(id) sprintf("#%s tbody tr:nth-child(%d)", id, 1:3)
  rt_row <- function(n) sprintf(with_attrs("#rt [role=row][<attr:id>='rt/row/%d']"), n)

  it("starts and draws every table with its rows ready to pin", {
    page$wait_connected()
    page$wait_count("#dtc tbody tr[<attr:pin>=manual]", 3)
    page$wait_count("#rt [role=row][<attr:pin>=manual]", 3)
    expect_identical(page$attr("#dtc tbody tr", "aria-keyshortcuts"), "P")
  })

  it("pins a DT row with the handle in the corner of its tip, and the row is not selected", {
    page$reset()
    pin_by_handle(rows_dt("dtc")[[2]])
    expect_identical(page$pinned(), "dtc/row/2")
    expect_true(page$evaluate(sprintf("document.querySelector('%s').textContent.includes('Foxes')", pin_css())))
    page$wait_reported("dtc_pin", "v === 'pinned'")
    expect_true(page$evaluate("document.querySelector('#dtc tbody tr.selected') === null"))
    # The reader's own pin: by the reader, with a click on the handle.
    expect_identical(
      page$evaluate("Shiny.shinyapp.$inputValues['dtc_pin'].by + '/' + Shiny.shinyapp.$inputValues['dtc_pin'].via"),
      "reader/click"
    )
    # One input for the table, which says which row: the data row, and no column for a row.
    expect_identical(
      page$evaluate("JSON.stringify(Shiny.shinyapp.$inputValues['dtc_pin'])"),
      paste0(
        "{\"state\":\"pinned\",\"text\":\"Foxes: 5 wins\",\"by\":\"reader\",\"via\":\"click\",\"reason\":null,",
        "\"target\":\"row\",\"row\":2,\"column\":null,\"id\":\"dtc/row/2\"}"
      )
    )
    page$press("Escape", wait = 0)
    page$wait_reported("dtc_pin", "v === 'closed'")
    expect_identical(page$pinned(), character())
  })

  # A row's pin stays where its hint was (#286): the left and top edges are the same within 1 px, by the handle and by
  # the P key, in DT and in reactable.
  it("keeps a pinned row's tip where its hint was, pinned by the handle or the P key", {
    rows <- list(dt = rows_dt("dtc")[[2]], reactable = rt_row(2L))
    for (kind in names(rows)) {
      for (by in c("handle", "key")) {
        page$reset()
        row <- rows[[kind]]
        page$scroll_to(row)
        page$hover(row)
        page$wait_pin_button()
        before <- page$rect(hint_css())
        if (by == "handle") {
          page$click_at(strip)
        } else {
          page$press("p", wait = 0)
        }
        page$wait_pinned()
        page$settle()
        after <- page$rect(pin_css())
        # In pixels, one at most: a half-pixel layout rounds either way.
        expect_lte(abs(after$left - before$left), 1, label = paste(kind, by, "left"))
        expect_lte(abs(after$top - before$top), 1, label = paste(kind, by, "top"))
      }
    }
    page$reset()
  })

  it("does not pin on a click of the row, and the click still selects it", {
    page$reset()
    page$click(rows_dt("dtc")[[1]], wait = 0.7) # a click that must not pin: nothing happening has no signal
    expect_identical(page$pinned(), character())
    page$wait_for("#dtc tbody tr.selected")
  })

  it("pins by the pin key from the row, and from a cell of the row, and nowhere else", {
    page$reset()
    page$focus("#dtc tbody tr:nth-child(3)")
    page$press("p", wait = 0)
    page$wait_for("[<attr:open>=pin]")
    expect_identical(page$pinned(), "dtc/row/3")
    page$wait_reported("dtc_pin", "v === 'pinned'")
    expect_identical(page$evaluate("Shiny.shinyapp.$inputValues['dtc_pin'].via"), "key")
    expect_identical(page$evaluate("Shiny.shinyapp.$inputValues['dtc_pin'].row"), 3L)
    page$press("Escape", wait = 0)
    page$wait_pins()
    # A cell with a tip of its own, inside a pinnable row: only the row can pin, so the key pins the row's tip.
    page$focus("#dtc tbody tr:nth-child(1) td:nth-child(3)")
    page$press("p", wait = 0)
    page$wait_pins("dtc/row/1")
    # The cell's own hint may be open too: Escape closes the hint, then the pin.
    for (i in 1:2) {
      if (length(page$pinned())) {
        page$press("Escape", wait = 0)
        page$settle(0.1)
      }
    }
    page$wait_pins()
    # No focus on the table: the key does nothing.
    page$blur()
    page$press("p", wait = 0.6) # the key must pin nothing: nothing happening has no signal
    expect_identical(page$pinned(), character())
  })

  it("keeps a pin on the same row number when Shiny draws the table again, on the new table's row", {
    page$reset()
    pin_by_handle(rows_dt("dtc")[[1]])
    expect_identical(page$pinned(), "dtc/row/1")
    page$evaluate(with_attrs("window.oldRow = document.querySelector('[<attr:open>=pin]'); 0"))
    poke("rerender")
    page$wait_until("window.oldRow.isConnected === false")
    page$wait_text(pin_css(), "Owls")
    expect_identical(page$pinned(), "dtc/row/1")
    expect_true(page$evaluate(with_attrs("document.querySelector('[<attr:open>=pin]').isConnected")))
    page$press("Escape", wait = 0)
    page$wait_pins()
    pin_by_handle(rows_dt("dtc")[[2]])
    expect_identical(page$pinned(), "dtc/row/2")
    page$press("Escape", wait = 0)
    page$wait_pins()
  })

  it("keeps a pin on its row when DT sorts, and closes it when the row leaves the page", {
    page$reset()
    pin_by_handle(rows_dt("dtc")[[1]])
    expect_identical(page$pinned(), "dtc/row/1")
    page$evaluate("$('#dtc table').DataTable().order([1, 'desc']).draw(); 0")
    page$wait_text("#dtc tbody td", like = "^Lynx")
    # Owls (data row 1) is now the second row on the page, and it still holds the pin.
    page$wait_attr("#dtc tbody tr:nth-child(2)", "<attr:open>", "pin")
    expect_identical(page$pinned(), "dtc/row/1")
    expect_true(page$evaluate(sprintf("document.querySelector('%s').textContent.includes('Owls')", pin_css())))
    page$evaluate("$('#dtc table').DataTable().search('Voles').draw(); 0")
    page$wait_gone("[<attr:open>=pin]")
    page$wait_reported("dtc_pin", "v === 'closed'")
    expect_identical(page$evaluate("Shiny.shinyapp.$inputValues['dtc_pin'].reason"), "gone")
    expect_identical(page$evaluate("Shiny.shinyapp.$inputValues['dtc_pin'].row"), 1L)
    page$evaluate("$('#dtc table').DataTable().search('').draw(); 0")
  })

  it("closes a pinned DT row of the server mode when the page changes", {
    page$reset()
    pin_by_handle(rows_dt("dts")[[1]])
    expect_identical(page$pinned(), "dts/row/1")
    page$evaluate("$('#dts table').DataTable().page(1).draw(false); 0")
    page$wait_gone("[<attr:open>=pin]")
    page$wait_reported("dts_pin", "v === 'closed'")
    page$evaluate("$('#dts table').DataTable().page(0).draw(false); 0")
  })

  it("pins a reactable row, keeps the row selection as it was, and closes the pin when the row nodes show other rows", {
    page$reset()
    pin_by_handle(rt_row(2))
    expect_identical(page$pinned(), "rt/row/2")
    page$wait_reported("rt_pin", "v === 'pinned'")
    expect_true(page$evaluate("document.querySelector('#rt .rt-tr.-selected, #rt [aria-selected=true]') === null"))
    # The server moves the table to its second page: React keeps the row nodes and gives them other rows, which must
    # not show under the pin made for the row it was.
    page$evaluate(sprintf(
      "window.sawRow5 = false; new MutationObserver(() => { const box = document.querySelector('%s'); if (box && box.textContent.includes('Voles')) window.sawRow5 = true; }).observe(document.body, { subtree: true, childList: true, characterData: true, attributes: true }); 0",
      pin_css()
    ))
    poke("page_to", "2")
    page$wait_for("#rt [role=row][<attr:id>=\"rt/row/5\"]")
    page$wait_reported("rt_pin", "v === 'closed'")
    expect_identical(page$pinned(), character())
    expect_false(page$evaluate("window.sawRow5"))
    # The layer closes the pin through the engine's host command, so the engine says who and why that way (a DT row that
    # leaves the page is closed by the engine itself, as "gone" by "data").
    expect_identical(
      page$evaluate("JSON.stringify(Shiny.shinyapp.$inputValues['rt_pin'])"),
      paste0(
        "{\"state\":\"closed\",\"text\":\"Foxes: 5 wins\",\"by\":\"host\",\"via\":\"command\",\"reason\":\"host\",",
        "\"target\":\"row\",\"row\":2,\"column\":null,\"id\":\"rt/row/2\"}"
      )
    )
    poke("page_to", "1")
    page$wait_for("#rt [role=row][<attr:id>=\"rt/row/2\"]")
  })

  it("keeps a pinned reactable row when it is given new data, with the new values in its tip", {
    page$reset()
    pin_by_handle(rt_row(1))
    expect_identical(page$pinned(), "rt/row/1")
    expect_true(page$evaluate(sprintf("document.querySelector('%s').textContent.includes('Owls')", pin_css())))
    poke("fresh")
    page$wait_text("#rt", "Lynx")
    page$wait_text(pin_css(), "Lynx")
    expect_identical(page$pinned(), "rt/row/1")
    page$press("Escape", wait = 0)
    page$wait_pins()
  })

  it("keeps a pinned DT row of the server mode when DT::replaceData() gives it new values", {
    page$reset()
    pin_by_handle(rows_dt("dts")[[2]])
    expect_identical(page$pinned(), "dts/row/2")
    poke("replace")
    page$wait_text("#dts", "Lynx")
    page$wait_text(pin_css(), "Voles")
    expect_identical(page$pinned(), "dts/row/2")
    page$press("Escape", wait = 0)
    page$wait_pins()
  })

  it("keeps a pin on its row when DT in server mode sorts it to another place on the page", {
    page$reset()
    # After DT::replaceData() the page shows Lynx (9 wins), Voles (1): sorted by wins, Voles comes first.
    page$evaluate("$('#dts table').DataTable().page(0).draw(false); 0")
    page$wait_for("#dts tbody tr:nth-child(2)[<attr:id>]")
    row <- page$attr("#dts tbody tr:nth-child(2)", "<attr:id>")
    team <- page$evaluate(
      with_attrs("JSON.parse(document.querySelector('#dts tbody tr:nth-child(2)').getAttribute('<attr:record>')).team")
    )
    pin_by_handle(rows_dt("dts")[[2]])
    expect_identical(page$pinned(), row)
    page$evaluate("$('#dts table').DataTable().order([1, 'asc']).draw(); 0")
    page$wait_text("#dts tbody tr:nth-child(1)", like = sprintf("^%s", team))
    page$wait_attr("#dts tbody tr:nth-child(1)", "<attr:open>", "pin")
    expect_identical(page$pinned(), row)
    expect_true(page$evaluate(sprintf("document.querySelector('%s').textContent.includes('%s')", pin_css(), team)))
    page$press("Escape", wait = 0)
    page$wait_pins()
  })

  it("names the inputs by the plain id inside a module, as the module's server reads them", {
    page$reset()
    page$wait_count("#m-dt tbody tr[<attr:pin>]", 6)
    pin_by_handle("#m-dt tbody tr:nth-child(1)")
    expect_match(page$pinned(), "^m-tips/row/[0-9]+$")
    page$wait_reported("m-tips_pin", "v === 'pinned'")
    page$wait_text("#m-seen_in", is = "inside: pinned")
    page$press("Escape", wait = 0)
    page$wait_reported("m-tips_pin", "v === 'closed'")
    page$wait_text("#m-seen_in", is = "inside: closed")
  })

  it("copies the code in a pinned row's tip, and grows the long form on the pin", {
    page$reset()
    page$evaluate(
      "Object.defineProperty(window, 'isSecureContext', { value: false }); window.copyFired = 0; document.addEventListener('copy', () => { window.copyFired += 1; }, true)"
    )
    pin_by_handle(rows_dt("dtq")[[1]])
    page$wait_for(sprintf("%s .%s-copy", pin_css(), css))
    page$wait_text(pin_css(), "7 wins this season")
    page$settle(0.5)
    page$click_at(sprintf("%s .%s-copy", pin_css(), css))
    page$wait_reported("dtq_copy", "v === 'sql'")
    # The copy input has the row's address too, with the copy's own fields.
    expect_identical(
      page$evaluate(
        "Shiny.shinyapp.$inputValues['dtq_copy'].row + '/' + Shiny.shinyapp.$inputValues['dtq_copy'].target"
      ),
      "1/row"
    )
    expect_equal(page$evaluate("window.copyFired"), 1)
    page$press("Escape", wait = 0)
    page$wait_pins()
  })

  it("shows a row's tip on a tap and pins it with a tap on the handle, in DT and in reactable", {
    page$reset()
    for (row in c(rows_dt("dtq")[[1]], rt_row(1))) {
      page$scroll_to(row)
      box <- page$rect(row)
      page$touch_tap(box$left + 20, (box$top + box$bottom) / 2)
      page$wait_for(hint_css())
      page$wait_pin_button()
      expect_true(page$evaluate(sprintf("document.querySelector('%s') === null", pin_css())))
      button <- page$rect(strip)
      page$touch_tap((button$left + button$right) / 2, (button$top + button$bottom) / 2)
      page$wait_pinned()
      page$touch_off()
      page$press("Escape", wait = 0)
      page$wait_pins()
      page$reset()
    }
  })

  it("keeps the handle at least 24 px and the words at least 11 px on a phone, and the handle reads in light and dark", {
    page$reset()
    page$viewport(375, 700)
    withr::defer(page$viewport(900, 700))
    # The colours the browser computed (not the ones the code set): rgb or rgba text as numbers.
    rgb <- function(js) as.numeric(strsplit(gsub("[^0-9.,]", "", page$evaluate(js)), ",")[[1]])
    luminance <- function(c) {
      lin <- function(v) if (v <= 0.03928) v / 12.92 else ((v + 0.055) / 1.055)^2.4
      0.2126 * lin(c[[1]] / 255) + 0.7152 * lin(c[[2]] / 255) + 0.0722 * lin(c[[3]] / 255)
    }
    contrast <- function(a, b) {
      hi <- max(luminance(a), luminance(b))
      lo <- min(luminance(a), luminance(b))
      (hi + 0.05) / (lo + 0.05)
    }
    hint_sel <- sprintf(".%s:not(.%s-pin)", css, css)
    backgrounds <- list()
    for (scheme in c("light", "dark")) {
      page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", scheme))
      page$reset()
      page$scroll_to(rows_dt("dtc")[[2]])
      page$hover(rows_dt("dtc")[[2]])
      page$wait_pin_button()
      button <- page$rect(strip)
      expect_gte(button$width, 24)
      expect_gte(button$height, 24)
      expect_gte(
        page$evaluate(sprintf("parseFloat(getComputedStyle(document.querySelector('%s')).fontSize)", hint_sel)),
        11
      )
      page$settle()
      background <- rgb(sprintf("getComputedStyle(document.querySelector('%s')).backgroundColor", hint_sel))
      glyph <- rgb("getComputedStyle(document.querySelector('.hc-tip-handle')).color")
      expect_length(background, 3L + (length(background) == 4L))
      expect_gte(contrast(glyph[1:3], background[1:3]), 3)
      backgrounds[[scheme]] <- background[1:3]
      expect_lte(page$rect(hint_sel)$right, 375)
      page$click_at(strip)
      page$wait_pinned()
      expect_lte(page$rect(pin_css())$right, 375)
      page$press("Escape", wait = 0)
      page$wait_pins()
    }
    # The dark page really gave the tip another background: the check above ran against both.
    expect_gt(luminance(backgrounds$light), luminance(backgrounds$dark) + 0.3)
    expect_identical(page$problems(), character())
  })
})
