skip_if_no_browser()

# tip_title(icon = ) in the page: a custom title icon is drawn, icon = FALSE removes the terminal preset's icon, and a
# shared template gives its title icon to every tip that uses it.
describe("the title icon of a tip", {
  svg <- htmltools::HTML(
    "<svg viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\"><path d=\"M3 17l6-6 4 4 8-8\"/></svg>"
  )
  item <- function(id, top, template, record = list(label = id), style = NULL) {
    place(
      tip_on(
        htmltools::tags$div(id, id = id, tabindex = "0", style = "width: 8rem"),
        template = template,
        record = record,
        style = style
      ),
      sprintf("top: %dpx; left: 40px;", top)
    )
  }
  css <- engine_names()$css
  hint <- sprintf(".%s:not(.%s-pin):not([hidden])", css, css)
  title_icon_sel <- sprintf("%s .%s-title-icon", hint, css)
  open <- function(page, id) {
    page$evaluate("document.activeElement?.blur()")
    page$mouse(890, 5, FALSE)
    expect_true(page$wait_closed())
    page$hold(0.4)
    page$hover(paste0("#", id))
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", hint)))
    page$settle()
  }
  has_title_icon <- function(page) {
    isTRUE(page$evaluate(sprintf("document.querySelector('%s') !== null", title_icon_sel)))
  }

  it("draws a custom title icon and removes the terminal preset's icon with FALSE", {
    file <- page_file(
      item("own", 60L, tip_template(tip_title("Revenue", icon = svg)), style = "swiss"),
      item("term_on", 180L, tip_template(tip_title("Shell")), style = "terminal"),
      item("term_off", 300L, tip_template(tip_title("Shell", icon = FALSE)), style = "terminal")
    )
    page <- local_page(file, environment())
    open(page, "own")
    expect_true(has_title_icon(page))
    open(page, "term_on")
    expect_true(has_title_icon(page))
    open(page, "term_off")
    expect_false(has_title_icon(page))
    expect_identical(page$problems(), character())
  })

  it("gives a shared template's title icon to two tips", {
    withr::defer(reset_templates())
    file <- page_file(
      tip_define(shared_card = tip_template(tip_title("{{ label }}", icon = svg))),
      item("first", 60L, "shared_card"),
      item("second", 180L, "shared_card")
    )
    page <- local_page(file, environment())
    open(page, "first")
    expect_true(has_title_icon(page))
    open(page, "second")
    expect_true(has_title_icon(page))
    expect_identical(page$problems(), character())
  })
})
