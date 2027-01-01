skip_if_no_browser()

# Words that come from data, a record filling a template's `{{ field }}`, stay text: a value that holds a tag shows its
# tags as written, and nothing in it runs. `window.hcRan` is the sentinel each value would set if it ran.
describe("a record value that holds HTML", {
  attack <- "<img src=\"x\" onerror=\"window.hcRan = 1\"><script>window.hcRan = 2</script>"
  item <- function(id, template) {
    tip_on(
      htmltools::tags$button(id = id, type = "button", id),
      template = template,
      record = list(note = attack)
    )
  }
  file <- page_file(
    place(item("in-text", tip_template(tip_text("Note: {{ note }}"))), "left: 40px; top: 40px;"),
    place(item("in-title", tip_template(tip_title("{{ note }}"))), "left: 40px; top: 200px;"),
    place(item("in-fields", tip_template(tip_fields(Note = "{{ note }}"))), "left: 40px; top: 360px;")
  )
  page <- local_page(file, environment())

  for (id in c("in-text", "in-title", "in-fields")) {
    it(paste("shows as text and runs nothing:", id), {
      expect_match(page$hover(paste0("#", id)), attack, fixed = TRUE)
      expect_identical(
        page$evaluate(sprintf("document.querySelectorAll('.%s img, .%1$s script').length", engine_names()$css)),
        0L
      )
      expect_true(page$evaluate("window.hcRan === undefined"))
      expect_identical(page$problems(), character())
    })
  }
})

# HTML the app author marks draws as HTML, in a hint, with its dependencies on the page.
describe("author HTML in a tip", {
  dir <- withr::local_tempdir()
  writeLines(".hc-demo-dep { color: rgb(1, 2, 3); }", file.path(dir, "demo.css"))
  dep <- htmltools::htmlDependency("hc-demo-dep", "1.0.0", src = c(file = dir), stylesheet = "demo.css")
  file <- page_file(
    place(
      tip_on(htmltools::tags$button(id = "saved", type = "button", "Save"), htmltools::tags$b("Saved")),
      "left: 40px; top: 40px;"
    ),
    place(
      tip_on(
        htmltools::tags$button(id = "styled", type = "button", "Styled"),
        template = tip_template(
          tip_title(htmltools::tags$i("Run 4")),
          tip_text(htmltools::attachDependencies(htmltools::tags$span(class = "hc-demo-dep", "Coloured"), dep))
        )
      ),
      "left: 40px; top: 220px;"
    )
  )
  page <- local_page(file, environment())
  css <- engine_names()$css

  it("draws HTML in the look of a title and loads the tags' stylesheet", {
    expect_match(page$hover("#styled"), "Run 4Coloured", fixed = TRUE)
    expect_true(page$evaluate(sprintf("document.querySelector('.%1$s:not([hidden]) .%1$s-title i') !== null", css)))
    expect_identical(
      page$evaluate(sprintf("getComputedStyle(document.querySelector('.%s:not([hidden]) .hc-demo-dep')).color", css)),
      "rgb(1, 2, 3)"
    )
    expect_identical(page$problems(), character())
  })
})

# tip_update() sends HTML from the server; the dependency of its tags is loaded then.
describe("author HTML sent by tip_update()", {
  skip_if_not_installed("shiny")
  app <- start_app(function() {
    dir <- tempfile("late-dep-")
    dir.create(dir)
    writeLines(".hc-late-dep { color: rgb(4, 5, 6); }", file.path(dir, "late.css"))
    late <- htmltools::htmlDependency("hc-late-dep", "1.0.0", src = c(file = dir), stylesheet = "late.css")
    dir2 <- tempfile("newer-dep-")
    dir.create(dir2)
    writeLines(".hc-late-dep { color: rgb(7, 8, 9); }", file.path(dir2, "newer.css"))
    newer <- htmltools::htmlDependency("hc-late-dep", "2.0.0", src = c(file = dir2), stylesheet = "newer.css")
    dir3 <- tempfile("order-dep-")
    dir.create(dir3)
    writeLines(".hc-order-dep { color: rgb(1, 2, 3); }", file.path(dir3, "order.css"))
    order <- htmltools::htmlDependency("hc-order-dep", "1.0.0", src = c(file = dir3), stylesheet = "order.css")
    ui <- shiny::fluidPage(
      tip_on(shiny::actionButton("run", "Run"), "Runs the check", id = "run_tip"),
      shiny::actionButton("later", "Later"),
      shiny::actionButton("newer", "Newer"),
      shiny::actionButton("twice", "Twice"),
      shiny::textOutput("done")
    )
    server <- function(input, output, session) {
      # Two updates in one flush: the first waits for its stylesheet, and the second must still land last.
      shiny::observeEvent(input$twice, {
        tip_update(
          "run_tip",
          text = htmltools::attachDependencies(htmltools::tags$span(class = "hc-order-dep", "First"), order)
        )
        tip_update("run_tip", text = "Second")
        output$done <- shiny::renderText("twice")
      })
      shiny::observeEvent(input$newer, {
        tip_update(
          "run_tip",
          text = htmltools::attachDependencies(htmltools::tags$span(class = "hc-late-dep", "Newer"), newer)
        )
        output$done <- shiny::renderText("newer")
      })
      shiny::observeEvent(input$later, {
        tip_update(
          "run_tip",
          text = htmltools::attachDependencies(htmltools::tags$span(class = "hc-late-dep", "Late"), late)
        )
        output$done <- shiny::renderText("sent")
      })
    }
    shiny::shinyApp(ui, server)
  })
  # Records, at the moment the tag takes its new template, whether the stylesheet has loaded: the page must load the
  # dependencies before it changes the tip.
  watch <- with_attrs(
    "window.hcLoadedFirst = [];
    new MutationObserver((records) => {
      for (const r of records) {
        if (r.attributeName === '<attr:template>') {
          window.hcLoadedFirst.push([...document.styleSheets].some((s) => (s.href ?? '').includes('late.css')));
        }
      }
    }).observe(document.documentElement, { subtree: true, attributes: true }); 0"
  )
  page <- local_page(app$url, environment())

  it("draws the new HTML with its stylesheet, loaded before the tip changes", {
    expect_true(page$wait_connected())
    page$evaluate(watch)
    page$click_now("#later", until = "document.getElementById('done').textContent === 'sent'")
    expect_true(page$wait_until("[...document.styleSheets].some((s) => (s.href ?? '').includes('late.css'))"))
    expect_identical(page$hover("#run"), "Late")
    expect_identical(
      page$evaluate(sprintf(
        "getComputedStyle(document.querySelector('.%s:not([hidden]) .hc-late-dep')).color",
        engine_names()$css
      )),
      "rgb(4, 5, 6)"
    )
    expect_true(all(unlist(page$evaluate("JSON.stringify(window.hcLoadedFirst)") |> jsonlite::fromJSON())))
    expect_identical(page$problems(), character())
  })

  it("keeps the version of a dependency already on the page, as Shiny does for any output", {
    page$mouse(5, 5)
    expect_true(page$wait_closed())
    page$click_now("#newer", until = "document.getElementById('done').textContent === 'newer'")
    expect_identical(page$hover("#run"), "Newer")
    # Nothing to wait for: Shiny skips a dependency whose name it has loaded, so no second sheet arrives.
    page$hold(0.7)
    expect_false(page$evaluate("[...document.styleSheets].some((s) => (s.href ?? '').includes('newer.css'))"))
    expect_identical(
      page$evaluate(sprintf(
        "getComputedStyle(document.querySelector('.%s:not([hidden]) .hc-late-dep')).color",
        engine_names()$css
      )),
      "rgb(4, 5, 6)"
    )
    expect_identical(page$problems(), character())
  })

  it("applies two updates in the order they were sent, though the first waits for its stylesheet", {
    page$mouse(5, 5)
    expect_true(page$wait_closed())
    page$click_now("#twice", until = "document.getElementById('done').textContent === 'twice'")
    expect_true(page$wait_until("[...document.styleSheets].some((s) => (s.href ?? '').includes('order.css'))"))
    # The first update applies once its sheet has loaded: let the page go quiet before reading the tip.
    page$settle()
    expect_identical(page$hover("#run"), "Second")
    expect_identical(page$problems(), character())
  })
})
