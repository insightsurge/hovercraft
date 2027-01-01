skip_if_no_browser()

# tip_toolbar(icons = ) in the page: the page's icons everywhere, a tag's own over them, and the engine's where neither gives
# one. A preset edited by a theme and icons keeps what they leave out.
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
        style = if (!is.null(icons)) tip_toolbar(icons = icons)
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
  css <- engine_names()$css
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
  more <- ".hc-more-slot"

  it("draws the page's icons, with a tag's own winning, in the hint and the pinned tip", {
    file <- page_of(use_hovercraft(
      style = tip_toolbar(icons = list(pin = icon("page-pin"), close = icon("page-close"), more = icon("page-more")))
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
          style = tip_toolbar(icons = list(pin = icon("near-pin")))
        ),
        `data-hc-icons` = to_json(list(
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

  it("goes back to the page's icon when a tag's own is taken off", {
    page <- local_page(page_of(), environment())
    open(page, "c")
    plain <- drawn(page, hint, handle)
    open(page, "b")
    expect_identical(drawn(page, hint, handle), "tag-pin|Pin|true")
    page$evaluate("document.getElementById('b').removeAttribute('data-hc-icons'); 0")
    open(page, "b")
    expect_identical(drawn(page, hint, handle), plain)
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

  # A preset is a look to edit, not to take or leave: a theme and toolbar given with its name replace what they say, and
  # the preset keeps the rest.
  it("draws the icons of an item that is added to the page later", {
    page <- local_page(page_of(use_hovercraft()), environment())
    page$evaluate(
      "const late = document.getElementById('b').cloneNode(true); late.id = 'late'; late.style.cssText = 'position: absolute; top: 300px; left: 300px; width: 8rem'; document.body.append(late); 0"
    )
    open(page, "late")
    expect_identical(drawn(page, hint, handle), "tag-pin|Pin|true")
  })

  it("edits a preset value by value with theme = and toolbar =", {
    card <- tip_template(
      head = tip_title("Median wait", kicker = "Desk"),
      body = list(tip_badge("Rising", status = "warning"), tip_fields(Owner = "R. Okafor"))
    )
    one <- function(id, top, style) {
      place(
        tip_on(
          htmltools::tags$div(id, id = id, tabindex = "0", style = "width: 8rem"),
          template = card,
          record = list(a = 1),
          id = paste0(id, "_tip"),
          pin = TRUE,
          style = style
        ),
        sprintf("top: %dpx; left: 40px;", top)
      )
    }
    edited <- tip_style(
      "modern",
      theme = tip_theme(
        heading = tip_box(fill = "#b91c1c"),
        label = tip_font(colour = c("#065f46", dark = "#6ee7b7"))
      ),
      toolbar = tip_toolbar(icons = list(pin = icon("own-pin")))
    )
    page <- local_page(page_file(one("plain", 300L, "modern"), one("edited", 520L, edited)), environment())
    look <- function(id) {
      open(page, id)
      page$settle()
      jsonlite::fromJSON(page$evaluate(sprintf(
        "(() => { const t = document.querySelector('%s'); const s = (q) => getComputedStyle(t.querySelector(q)); return JSON.stringify({ heading: s('.%2$s-heading').backgroundColor, label: s('dt').color, badge: s('.%2$s-badge').backgroundColor, kicker: s('.%2$s-kicker').color, radius: getComputedStyle(t).borderTopLeftRadius, chip: s('.%2$s-handle').borderTopLeftRadius, icon: t.querySelector('.%2$s-handle').firstElementChild.getAttribute('class') ?? 'svg' }); })()",
        hint,
        css
      )))
    }
    plain <- look("plain")
    got <- look("edited")
    expect_identical(c(got$heading, got$label), c("rgb(185, 28, 28)", "rgb(6, 95, 70)"))
    expect_false(identical(plain$heading, got$heading))
    expect_identical(got$icon, "own-pin")
    expect_identical(plain$icon, "svg")
    for (kept in c("badge", "kicker", "radius", "chip")) {
      expect_identical(got[[kept]], plain[[kept]], info = kept)
    }
    expect_identical(page$problems(), character())
  })

  it("gives the rows of a table their style's icons", {
    skip_if_not_installed("shiny")
    skip_if_not_installed("DT")
    app <- start_app(function() {
      ui <- bslib::page_fluid(DT::DTOutput("t"))
      server <- function(input, output, session) {
        output$t <- DT::renderDT(
          tip_table(
            DT::datatable(data.frame(team = c("Owls", "Hares")), rownames = FALSE, options = list(dom = "t")),
            rows = tip_spec(
              "{{ team }}",
              pin = TRUE,
              style = tip_toolbar(icons = list(pin = htmltools::tags$span("*", class = "row-pin")))
            ),
            id = "t"
          ),
          server = FALSE
        )
      }
      shiny::shinyApp(ui, server)
    })
    page <- local_page(app$url, environment())
    row <- with_attrs("#t tbody tr[<attr:id>=\"t/row/1\"]")
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", row)))
    page$settle()
    page$hover(row)
    expect_true(page$wait_pin_button())
    expect_identical(drawn(page, hint, handle), "row-pin|Pin|true")
  })
})
