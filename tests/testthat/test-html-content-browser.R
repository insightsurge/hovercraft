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

# A placeholder in the author's HTML is filled as text: the record's value never becomes markup.
describe("a placeholder inside author HTML", {
  attack <- "<img src=\"x\" onerror=\"window.hcRan = 1\"><script>window.hcRan = 2</script>"
  file <- page_file(
    place(
      tip_on(
        htmltools::tags$button(id = "bold-note", type = "button", "Note"),
        htmltools::tags$b(class = "author", "Note: {{ note }}"),
        record = list(note = attack)
      ),
      "left: 40px; top: 40px;"
    ),
    place(
      tip_on(
        htmltools::tags$button(id = "html-title", type = "button", "Title"),
        template = tip_template(
          tip_title(htmltools::tags$i("{{ note }}")),
          tip_badge(htmltools::tags$span("{{ note }}"), status = "info")
        ),
        record = list(note = attack)
      ),
      "left: 40px; top: 220px;"
    ),
    place(
      tip_on(
        htmltools::tags$button(id = "bare-lt", type = "button", "Less"),
        htmltools::HTML("<b>1 < 2 {{ team }}</b>"),
        record = list(team = "Owls")
      ),
      "left: 40px; top: 400px;"
    )
  )
  page <- local_page(file, environment())

  it("is filled as text in an html title and badge, and runs nothing", {
    expect_identical(page$hover("#html-title"), paste0(attack, attack))
    expect_identical(
      page$evaluate(sprintf("document.querySelectorAll('.%s img, .%1$s script').length", engine_names()$css)),
      0L
    )
    expect_true(page$evaluate("window.hcRan === undefined"))
  })

  it("reads a bare < as text and still fills the placeholder after it", {
    expect_identical(page$hover("#bare-lt"), "1 < 2 Owls")
  })

  it("is filled as text inside the author's tag, and runs nothing", {
    expect_match(page$hover("#bold-note"), paste("Note:", attack), fixed = TRUE)
    expect_identical(
      page$evaluate(sprintf("document.querySelector('.%s b.author')?.textContent", engine_names()$css)),
      paste("Note:", attack)
    )
    expect_identical(
      page$evaluate(sprintf("document.querySelectorAll('.%s img, .%1$s script').length", engine_names()$css)),
      0L
    )
    expect_true(page$evaluate("window.hcRan === undefined"))
    expect_identical(page$problems(), character())
  })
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

  it("shows a tag as bold words in the hint", {
    expect_identical(page$hover("#saved"), "Saved")
    bold <- page$evaluate(sprintf(
      "(() => { const b = document.querySelector('.%s:not([hidden]) b');
        return b ? getComputedStyle(b).fontWeight : ''; })()",
      css
    ))
    expect_gte(as.numeric(bold), 600)
    expect_identical(page$problems(), character())
  })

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

# A table row tip written as HTML, with the row's value filled in as text.
describe("author HTML in a table row tip", {
  skip_if_not_installed("DT")
  scores <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  dir <- withr::local_tempdir()
  file <- file.path(dir, "page.html")
  htmltools::save_html(
    tip_table(DT::datatable(scores, rownames = FALSE), rows = htmltools::tags$b("{{ team }}")),
    file,
    libdir = "lib"
  )
  page <- local_page(file, environment())

  it("shows the row's value in bold", {
    expect_true(page$wait_until(with_attrs("document.querySelector('tbody tr[<attr:template>]') !== null")))
    expect_identical(page$hover("tbody tr:first-child td:first-child"), "Owls")
    expect_identical(
      page$evaluate(sprintf("document.querySelector('.%s:not([hidden]) b')?.textContent", engine_names()$css)),
      "Owls"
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

# Table cells and headers, and a long form, given as HTML.
describe("author HTML in table cells, headers and a long form", {
  skip_if_not_installed("DT")
  scores <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  dir <- withr::local_tempdir()
  file <- file.path(dir, "page.html")
  htmltools::save_html(
    htmltools::tagList(
      tip_table(
        DT::datatable(scores, rownames = FALSE),
        cells = list(wins = htmltools::tags$i("{{ wins }} wins")),
        headers = list(wins = htmltools::tags$u("Games won"))
      ),
      htmltools::div(
        style = "margin-top: 40px;",
        tip_on(
          htmltools::tags$button(id = "long", type = "button", "Long"),
          "Short",
          more = tip_more(htmltools::tags$em(class = "long-html", "The long form"), on = "hover")
        )
      )
    ),
    file,
    libdir = "lib"
  )
  page <- local_page(file, environment())
  css <- engine_names()$css
  inside <- function(selector) {
    page$evaluate(sprintf("document.querySelector('.%s:not([hidden]) %s')?.textContent ?? ''", css, selector))
  }

  it("draws a cell's and a header's HTML", {
    expect_true(page$wait_until(with_attrs("document.querySelector('tbody td[<attr:template>]') !== null")))
    expect_identical(page$hover("tbody tr:first-child td:nth-child(2)"), "7 wins")
    expect_identical(inside("i"), "7 wins")
    expect_identical(page$hover("thead th:nth-child(2)"), "Games won")
    expect_identical(inside("u"), "Games won")
  })

  it("draws a long form given as HTML", {
    expect_match(page$hover("#long"), "The long form", fixed = TRUE)
    expect_identical(inside("em.long-html"), "The long form")
    expect_identical(page$problems(), character())
  })
})

# A preset that draws its title in white on a coloured band drew the HTML title in white with no band (#517).
describe("a title given as HTML (#517)", {
  presets <- preset_names()
  item <- function(id, preset, title, left, top) {
    place(
      tip_on(
        htmltools::tags$button(id = id, type = "button", id),
        template = tip_template(tip_title(title), tip_text("Some words under it")),
        style = preset
      ),
      sprintf("left: %dpx; top: %dpx;", left, top)
    )
  }
  file <- page_file(
    use_hovercraft(),
    Map(
      function(preset, top) {
        list(
          item(paste0(preset, "-html"), preset, htmltools::HTML("An <i>HTML</i> title"), 40L, top),
          item(paste0(preset, "-text"), preset, "A text title", 440L, top)
        )
      },
      presets,
      # The presets share the window's 700 px, however many there are.
      seq(20L, by = 600L %/% length(presets), length.out = length(presets))
    )
  )
  page <- local_page(file, environment())
  # The colour of the open hint's title, and the fill drawn behind it: that of the nearest element that has one.
  title_look <- function(id) {
    page$hover(paste0("#", id))
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const title = document.querySelector('.%1$s:not([hidden]) .%1$s-title'); let at = title;",
        " while (getComputedStyle(at).backgroundColor === 'rgba(0, 0, 0, 0)') at = at.parentElement;",
        " return JSON.stringify([getComputedStyle(title).color, getComputedStyle(at).backgroundColor]); })()"
      ),
      engine_names()$css
    )))
  }

  for (mode in c("light", "dark")) {
    it(paste("is as readable as a title given as text, in", mode), {
      page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
      for (preset in presets) {
        got <- title_look(paste0(preset, "-html"))
        expect_gte(contrast_ratio(got[[1]], got[[2]]), 4.5, label = paste("the contrast in", preset))
        expect_identical(got, title_look(paste0(preset, "-text")), info = preset)
      }
      expect_identical(page$problems(), character())
    })
  }
})
