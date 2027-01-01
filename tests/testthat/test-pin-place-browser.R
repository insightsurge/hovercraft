skip_if_no_browser()

# A short form that holds a live output (#285): the output is moved into the pinned box, which made the engine measure
# it empty and place it at the window's edge (4 px). However it is pinned, the pin stays where the hint was. A resize
# event that does not change the window's size leaves a pinned tip where it is, even one wider than its item.
describe("a pinned tip whose short form holds a tip_output()", {
  # The app runs in its own process, where the test helpers (`place()`) are not loaded: items are placed inline.
  app <- start_app(function() {
    ui <- shiny::fluidPage(
      use_hovercraft(),
      tip_define(
        short = tip_template(
          tip_title("{{ name }}"),
          tip_text("A tip whose short form holds a live output:"),
          tip_output("out")
        )
      ),
      shiny::textOutput("out"),
      htmltools::div(
        style = "position: absolute; left: 188px; top: 80px;",
        tip_on(
          shiny::actionButton("two", "Item two"),
          template = "short",
          record = list(name = "Item two"),
          id = "tip_two",
          pin = TRUE
        )
      ),
      htmltools::div(
        style = "position: absolute; left: 188px; top: 300px;",
        tip_on(
          shiny::actionButton("three", "Three"),
          "A tip of words alone, with no output in it, and wider than the item it belongs to.",
          id = "tip_three",
          pin = TRUE
        )
      )
    )
    server <- function(input, output, session) {
      output$out <- shiny::renderText("An output in the short form, drawn by the server.")
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(app$url, environment())
  css <- engine_names()$css
  hint <- sprintf(".%1$s:not(.%1$s-pin):not([hidden])", css)
  pin <- sprintf(".%s-pin:not([hidden])", css)

  # Hovers the item until its hint shows the output, and gives the hint's place.
  open_hint <- function() {
    page$hover("#two")
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s')?.textContent.includes('drawn by the server') === true",
      hint
    )))
    page$rect(hint)
  }
  # The pinned box starts where the hint was, and is not pushed to the window's edge.
  expect_in_place <- function(before, how) {
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s')?.textContent.includes('drawn by the server') === true",
      pin
    )))
    # The engine places the pin again once Shiny has drawn the output in it (a resize about 55 ms later): read it after.
    page$settle()
    after <- page$rect(pin)
    expect_lte(
      abs(after$left - before$left),
      1,
      label = paste(how, "pinned left", after$left, "hint left", before$left)
    )
    expect_lte(abs(after$top - before$top), 1, label = paste(how, "pinned top", after$top, "hint top", before$top))
    expect_gt(after$left, 5, label = paste(how, "pinned left", after$left))
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
    page$mouse(5, 5)
    expect_true(page$wait_closed())
  }

  it("stays where the hint was when pinned by the P key", {
    before <- open_hint()
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    expect_in_place(before, "key")
  })

  it("stays where the hint was when pinned by resting in it", {
    before <- open_hint()
    spot <- page$centre(hint)
    page$mouse(spot[[1]], spot[[2]])
    expect_true(page$wait_pinned())
    expect_in_place(before, "rest")
  })

  it("keeps a pinned tip wider than its item where it is on a resize event that does not change the window's size", {
    page$hover("#three")
    expect_true(page$wait_open())
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    page$settle()
    before <- page$rect(pin)
    item <- page$rect("#three")
    expect_gt(before$width, item$width, label = paste("pin width", before$width, "item width", item$width))
    page$evaluate("window.dispatchEvent(new Event('resize')); 0")
    page$settle()
    after <- page$rect(pin)
    expect_lte(abs(after$left - before$left), 1, label = paste("left before", before$left, "after", after$left))
    expect_lte(abs(after$top - before$top), 1, label = paste("top before", before$top, "after", after$top))
    page$evaluate("window.Hovercraft.close(); 0")
    expect_true(page$wait_unpinned())
  })
})
