skip_if_no_browser()

# icons = in the page: the page's icons everywhere, a tag's own over them, and the engine's where neither gives one.
describe("the icons of a tip's buttons", {
  icon <- function(class) htmltools::tags$span("*", class = class)
  item <- function(id, top, ..., icons = NULL, more = NULL) {
    place(
      tip_on(
        htmltools::tags$div(id, id = id, tabindex = "0", style = "width: 8rem", ...),
        "Words.",
        id = paste0(id, "_tip"),
        pin = TRUE,
        more = more,
        icons = icons
      ),
      sprintf("top: %dpx; left: 40px;", top)
    )
  }
  top_more <- tip_more("Long words.", where = "top")
  page_of <- function(..., env = parent.frame()) {
    page_file(
      .env = env,
      ...,
      item("a", 60L, more = top_more),
      item("b", 200L, more = top_more, icons = list(pin = icon("tag-pin"), more = icon("tag-more"))),
      item("c", 340L)
    )
  }
  css <- tip_names()$css
  hint <- sprintf(".%s:not(.%s-pin):not([hidden])", css, css)
  pin <- sprintf(".%s.%s-pin:not([hidden])", css, css)
  drawn <- function(page, box, button) {
    page$evaluate(sprintf(
      "(() => { const b = document.querySelector('%s %s'); const n = b?.firstElementChild; return b ? (n?.getAttribute('class') || n?.localName || b.textContent) + '|' + b.getAttribute('aria-label') + '|' + (n?.getAttribute('aria-hidden') ?? '') : ''; })()",
      box,
      button
    ))
  }
  open <- function(page, id) {
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
    page$evaluate("document.activeElement?.blur()")
    page$mouse(890, 5, FALSE)
    expect_true(page$wait_closed())
    # The engine's own close delay for the tip the pointer just left: no signal says it has run out.
    page$hold(0.4)
    page$hover(paste0("#", id))
    expect_true(page$wait_pin_button())
  }
  pin_it <- function(page) {
    at <- page$centre(sprintf("%s .%s-handle", hint, css))
    page$mouse(at[[1]], at[[2]], click = TRUE)
    expect_true(page$wait_pinned())
  }
  handle <- sprintf(".%s-handle", css)
  close <- sprintf(".%s-close", css)
  more <- ".hovercraft-more-slot"

  it("draws the page's icons, with a tag's own winning, in the hint and the pinned tip", {
    file <- page_of(use_hovercraft(
      icons = list(pin = icon("page-pin"), close = icon("page-close"), more = icon("page-more"))
    ))
    page <- local_page(file, environment())
    open(page, "a")
    expect_identical(drawn(page, hint, handle), "page-pin|Pin|true")
    expect_identical(drawn(page, hint, more), "page-more|More|true")
    pin_it(page)
    expect_identical(drawn(page, pin, close), "page-close|Close|true")
    expect_identical(drawn(page, pin, more), "page-more|More|true")
    open(page, "b")
    expect_identical(drawn(page, hint, handle), "tag-pin|Pin|true")
    expect_identical(drawn(page, hint, more), "tag-more|More|true")
    pin_it(page)
    expect_identical(drawn(page, pin, close), "page-close|Close|true")
    expect_identical(drawn(page, pin, more), "tag-more|More|true")
    expect_identical(page$problems(), character())
  })

  it("takes the nearer of two tags' icons, button by button", {
    inner <- place(
      htmltools::tags$div(
        tip_on(
          htmltools::tags$div(
            "inner",
            id = "inner",
            tabindex = "0",
            style = "width: 8rem"
          ),
          "Words.",
          id = "inner_tip",
          pin = TRUE,
          icons = list(pin = icon("near-pin"))
        ),
        `data-hovercraft-icons` = tip_json(list(
          pin = "<span class=\"far-pin\">*</span>",
          close = "<span class=\"far-close\">*</span>"
        ))
      ),
      "top: 60px; left: 40px;"
    )
    page <- local_page(page_file(inner), environment())
    open(page, "inner")
    expect_identical(drawn(page, hint, handle), "near-pin|Pin|true")
    pin_it(page)
    expect_identical(drawn(page, pin, close), "far-close|Close|true")
  })

  it("draws the engine's icons with none given: the x on Close", {
    page <- local_page(page_of(), environment())
    open(page, "a")
    expect_identical(drawn(page, hint, handle), "svg|Pin|true")
    expect_identical(drawn(page, hint, more), "svg|More|true")
    pin_it(page)
    expect_identical(page$evaluate(sprintf("document.querySelector('%s %s').textContent", pin, close)), "×")
    open(page, "c")
    expect_identical(drawn(page, hint, handle), "svg|Pin|true")
  })
})
