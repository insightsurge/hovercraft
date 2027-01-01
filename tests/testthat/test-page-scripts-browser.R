skip_if_no_browser()

# The page scripts of the interim branch (hovercraft #149): the key announcements as a list of keys, and a More button
# that does not stay on a plain hint. Static pages, no Shiny.
describe("the page scripts on a static page", {
  it("takes the pin key out of a list of keys and leaves the others", {
    page <- local_page(
      page_file(
        use_hovercraft(keys = c(pin = FALSE)),
        tip_on(htmltools::tags$button("Both", id = "both"), "Text", more = "Long", pin = TRUE, id = "both"),
        tip_on(htmltools::tags$button("Pin", id = "pin_only"), "Text", pin = TRUE, id = "pin_only")
      )
    )
    page$wait_attr("#both", "aria-keyshortcuts", "M")
    page$wait_attr("#pin_only", "aria-keyshortcuts", NULL)
  })

  it("takes the M key out of a list of keys, and the attribute goes when no key is left", {
    page <- local_page(
      page_file(
        use_hovercraft(keys = c(more = FALSE)),
        tip_on(htmltools::tags$button("Both", id = "both"), "Text", more = "Long", pin = TRUE, id = "both"),
        tip_on(htmltools::tags$button("More", id = "more_only"), "Text", more = "Long", id = "more_only")
      )
    )
    page$wait_attr("#both", "aria-keyshortcuts", "P")
    page$wait_attr("#more_only", "aria-keyshortcuts", NULL)
  })

  it("leaves a key of the page's own, and takes the pin key out of a list it shares with one", {
    page <- local_page(
      page_file(
        use_hovercraft(keys = c(pin = FALSE)),
        tip_on(htmltools::tags$button("Own", id = "own"), "Text", pin = TRUE, id = "own")
      )
    )
    page$wait_attr("#own", "aria-keyshortcuts", NULL)
    # The page gives the item a key of its own next to the pin key: the attribute is watched, and only P goes.
    page$evaluate("document.getElementById('own').setAttribute('aria-keyshortcuts', 'Alt+R P'); 0")
    page$wait_attr("#own", "aria-keyshortcuts", "Alt+R")
    # A key of the page's own that is no hovercraft key stays whole.
    page$evaluate("document.getElementById('own').setAttribute('aria-keyshortcuts', 'Alt+R'); 0")
    page$wait_attr("#own", "aria-keyshortcuts", "Alt+R")
  })

  it("takes the keys off an item that is inserted later", {
    page <- local_page(
      page_file(
        use_hovercraft(keys = FALSE),
        tip_on(htmltools::tags$button("First", id = "first"), "Text", more = "Long", pin = TRUE, id = "first")
      )
    )
    page$wait_attr("#first", "aria-keyshortcuts", NULL)
    page$evaluate(sprintf(
      "(() => { const b = document.createElement('button'); b.id = 'late'; b.setAttribute('%s', 'Late'); b.setAttribute('%s', ''); b.setAttribute('%s', 'late'); b.setAttribute('aria-keyshortcuts', 'P M'); document.body.append(b); })()",
      engine_attribute("tip"),
      engine_attribute("pin"),
      engine_attribute("id")
    ))
    page$wait_attr("#late", "aria-keyshortcuts", NULL)
  })

  it("takes the M key out of an item that has More and no tip id or pin", {
    for (keys in list(c(more = FALSE), FALSE)) {
      page <- local_page(
        page_file(
          use_hovercraft(keys = keys),
          tip_on(htmltools::tags$button("Bare", id = "bare"), "Text", more = "Long")
        )
      )
      page$wait_attr("#bare", "aria-keyshortcuts", NULL)
    }
  })

  it("opens a hint short that is shown again while the last one is still fading", {
    page <- local_page(
      page_file(
        use_hovercraft(),
        place(
          tip_on(htmltools::tags$button("Long", id = "lg"), "Short words", more = "Long form words", id = "lg"),
          "left: 60px; top: 100px;"
        )
      )
    )
    page$hover("#lg")
    page$wait_count(".hc-more-strip-button", 1)
    page$click_now(".hc-more-strip-button")
    page$wait_text(hint_css(), "Long form words")
    # The pointer leaves; as soon as the engine has closed the hint, the page shows it again (its button still fades).
    page$mouse(890, 690)
    page$wait_attr("#lg", "<attr:open>", NULL)
    page$evaluate("window.Hovercraft.show(document.getElementById('lg')); 0")
    page$wait_text(hint_css(), "Short words")
    expect_identical(
      page$evaluate(
        "document.querySelector('.hc-tip:not(.hc-tip-pin):not([hidden])').textContent.includes('Long form words')"
      ),
      FALSE
    )
    expect_identical(page$text(".hc-more-strip-button"), "More")
  })

  it("closes the pin whose More button has the focus on Escape, not the newest pin", {
    page <- local_page(
      page_file(
        use_hovercraft(max_pins = 3),
        place(
          tip_on(htmltools::tags$button("One", id = "one"), "Short one", more = "Long one", id = "one", pin = TRUE),
          "left: 40px; top: 60px;"
        ),
        place(
          tip_on(htmltools::tags$button("Two", id = "two"), "Short two", more = "Long two", id = "two", pin = TRUE),
          "left: 400px; top: 60px;"
        )
      )
    )
    for (id in c("one", "two")) {
      page$pin(sprintf("#%s", id))
    }
    page$wait_count(".hc-more-strip-button", 2)
    # The button that sits on the box of the first (older) pin takes the focus.
    page$evaluate(
      "(() => { const box = [...document.querySelectorAll('.hc-tip-pin:not([hidden])')].find((b) => b.textContent.includes('Short one')); const r = box.getBoundingClientRect(); [...document.querySelectorAll('.hc-more-strip-button')].find((b) => { const q = b.getBoundingClientRect(); return q.left >= r.left && q.right <= r.right && q.top >= r.top && q.bottom <= r.bottom; }).focus(); })()"
    )
    page$press("Escape", wait = 0)
    page$wait_count(pin_css(), 1)
    page$wait_text(pin_css(), "Short two")
    # The first pin is closed: the item is not pinned. (The focus goes back to it, which may show its hint, so the item
    # can carry the hint's mark a moment later; the test used to read it before that.)
    expect_identical(
      page$evaluate(with_attrs("document.getElementById('one').getAttribute('<attr:open>') === 'pin'")),
      FALSE
    )
  })

  it("keeps the room for the button under the last line of a bottom sheet", {
    page <- local_page(
      page_file(
        use_hovercraft(),
        place(
          tip_on(
            htmltools::tags$button("Sheet", id = "sh"),
            "Short words for the sheet that are a few lines long when the window is narrow.",
            more = "Long form words for the sheet that are a few lines long when the window is narrow.",
            id = "sh",
            pin = TRUE
          ),
          "left: 20px; top: 100px;"
        )
      )
    )
    page$resize(375, 700)
    page$pin("#sh")
    page$wait_for(".hc-tip-pin[data-side=\"sheet\"]:not([hidden])")
    page$wait_count(".hc-more-strip-button", 1)
    # The button starts below the last text of the sheet.
    page$wait_until(
      "(() => { const box = document.querySelector('.hc-tip-pin[data-side=\"sheet\"]'); const texts = box.querySelectorAll('.hc-tip-text'); const b = document.querySelector('.hc-more-strip-button').getBoundingClientRect(); return b.top >= texts[texts.length - 1].getBoundingClientRect().bottom; })()"
    )
  })

  it("closes the More button of a hint at once when the next hint has no long form", {
    page <- local_page(
      page_file(
        use_hovercraft(),
        place(
          tip_on(htmltools::tags$button("Long", id = "lg"), "Short words", more = "Long form words", id = "lg"),
          "left: 60px; top: 100px;"
        ),
        place(tip_on(htmltools::tags$button("Plain", id = "pl"), "Plain words", id = "pl"), "left: 200px; top: 100px;")
      )
    )
    page$hover("#lg")
    page$wait_count(".hc-more-strip-button", 1)
    # Straight onto the neighbour, the pointer never leaving the page's items for long.
    to <- page$centre("#pl")
    page$mouse(to[[1]], to[[2]])
    page$wait_text(hint_css(), "Plain words")
    # The button of the first hint stays no longer than the hint, not for the 600 ms it lingers when a hint fades.
    expect_identical(page$count(".hc-more-strip-button"), 0L)
  })
})

# The page scripts in a Shiny app: a disabled input's tip id and events, the tab stops of a pinned tip, the order of the
# start script when renderUI() adds a template, and the pool limit of a table next to a plain pin.
describe("the page scripts in a Shiny app", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("callr")
  skip_if_not_installed("httpuv")
  skip_if_not_installed("pkgload")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  scores <- team_scores(3)
  page <- local_app(
    function(scores) {
      ui <- bslib::page_fluid(
        use_hovercraft(max_pins = 2),
        # The inline template is defined by the dependency of the tag renderUI() draws: it arrives with the element.
        shiny::actionButton("draw", "Draw"),
        shiny::uiOutput("late"),
        tip_on(shiny::textInput("tx", "Name"), "Help text", id = "x_tip", events = "hint", when_disabled = "Locked"),
        shiny::verbatimTextOutput("hint_seen"),
        tip_on(
          htmltools::tags$button("Out", id = "out", type = "button"),
          template = tip_template(tip_text("See [the docs](https://example.com/)."), tip_output("live")),
          more = "The long form.",
          pin = TRUE,
          id = "out_tip"
        ),
        shiny::textOutput("live"),
        DT::DTOutput("dt"),
        DT::DTOutput("dtp"),
        tip_on(htmltools::tags$button("Plain", id = "pl", type = "button"), "Plain pinned tip", pin = TRUE, id = "pl")
      )
      server <- function(input, output, session) {
        output$live <- shiny::renderText("Live text")
        output$hint_seen <- shiny::renderText(paste(unlist(input$x_tip_hint[c("state")]), collapse = " "))
        output$late <- shiny::renderUI({
          shiny::req(input$draw)
          tip_on(
            htmltools::tags$span("Late item", id = "late_item"),
            "Count: {{ n }}",
            record = list(n = 1),
            id = "late_tip"
          )
        })
        output$dtp <- DT::renderDT(
          tip_table(
            DT::datatable(scores, rownames = FALSE, options = list(dom = "t")),
            rows = tip_spec("**{{ team }}**", more = "The long form of {{ team }}.", pin = TRUE, to = "in_place"),
            id = "dtp",
            style = tip_style(theme = tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff"), mode = "light"))
          ),
          server = FALSE
        )
        output$dt <- DT::renderDT(
          tip_table(
            DT::datatable(scores, rownames = FALSE, options = list(dom = "t")),
            rows = tip_spec("**{{ team }}**", more = "The long form of {{ team }}.", pin = TRUE),
            id = "dt",
            max_pins = 1
          ),
          server = FALSE
        )
      }
      shiny::shinyApp(ui, server)
    },
    scores = scores,
    page = list(warnings = TRUE)
  )
  not_defined <- function() grep("not defined", page$warnings(), value = TRUE)
  open_pins <- "[...document.querySelectorAll('.hc-tip-pin:not([hidden])')]"

  page$wait_count("#dt tbody tr[<attr:id>]", 3)

  it("does not say a template is not defined when renderUI() draws a tag with an inline template", {
    expect_identical(not_defined(), character())
    page$click_now("#draw")
    page$wait_for("#late_item")
    page$settle()
    expect_identical(not_defined(), character())
  })

  it("gives the wrapper of a disabled input the tip id and events of the tagged element", {
    page$evaluate("document.getElementById('tx').disabled = true; 0")
    wrapper <- sprintf("document.getElementById('tx').closest('.%s')", disabled_class())
    page$wait_until(sprintf("%s.getAttribute('%s') === 'x_tip'", wrapper, engine_attribute("id")))
    expect_identical(
      page$evaluate(sprintf("%s.getAttribute('%s')", wrapper, shiny_attribute())),
      "hint"
    )
    # The hint input is the tip's own, by the tip id the page gave.
    page$hover(sprintf(".%s", disabled_class()))
    page$wait_text("#hint_seen", "shown")
    page$evaluate("document.getElementById('tx').disabled = false; 0")
  })

  it("sends Shift+Tab from More to the tip's last visible control", {
    page$pin("#out")
    page$wait_until(sprintf(
      "%s.some((b) => b.textContent.includes('the docs')) && document.querySelectorAll('.hc-more-strip-button').length === 1",
      open_pins
    ))
    # The output's Retry button is in the box, hidden: it is no tab stop.
    expect_identical(
      page$evaluate("document.querySelector('.hc-tip-pin .hc-output-retry')?.closest('[hidden]') !== null"),
      TRUE
    )
    # Back from More to the link, not to a button nobody can see (the Retry button is the last of the tip's buttons).
    page$focus(".hc-more-strip-button")
    page$evaluate(
      "document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: 'Tab', shiftKey: true, bubbles: true, cancelable: true })); 0"
    )
    page$wait_until("document.activeElement?.matches('.hc-tip-pin a[href]')")
    page$close_all()
  })

  it("puts a table row's More button on the row's own box when its pool closes an older row", {
    # The table's pool allows one row; the app's allows two. Row 1, then the plain tag, then row 2: row 1 closes while
    # row 2 opens, and the button of row 2 must land on row 2's box, not on the plain tag's.
    page$pin_key(with_attrs("#dt tbody tr[<attr:id>=\"dt/row/1\"]"))
    page$wait_until(sprintf("%s.some((b) => b.textContent.includes('Owls'))", open_pins))
    page$pin("#pl")
    page$wait_until(sprintf("%s.some((b) => b.textContent.includes('Plain pinned'))", open_pins))
    page$pin_key(with_attrs("#dt tbody tr[<attr:id>=\"dt/row/2\"]"))
    page$wait_until(sprintf(
      "%s.some((b) => b.textContent.includes('Foxes')) && !%s.some((b) => b.textContent.includes('Owls'))",
      open_pins,
      open_pins
    ))
    on_box <- paste0(
      "(text) => { const box = ",
      open_pins,
      ".find((b) => b.textContent.includes(text)); const r = box.getBoundingClientRect();",
      " return [...document.querySelectorAll('.hc-more-strip-button')].filter((b) => { const q = b.getBoundingClientRect();",
      " const x = q.left + q.width / 2; const y = q.top + q.height / 2; return x >= r.left && x <= r.right && y >= r.top && y <= r.bottom; }).length; }"
    )
    page$wait_until(sprintf("(%s)('Foxes') === 1", on_box))
    expect_identical(page$evaluate(sprintf("(%s)('Plain pinned')", on_box)), 0L)
    page$close_all()
  })

  it("gives the More button of an in-place panel the colours of the panel's box", {
    page$pin_key(with_attrs("#dtp tbody tr[<attr:id>=\"dtp/row/1\"]"))
    page$wait_for("#dtp [data-hc-panel] .hc-more-strip-button")
    colours <- "
      (() => {
        const box = document.querySelector('#dtp [data-hc-panel] .hc-tip');
        const button = document.querySelector('#dtp [data-hc-panel] .hc-more-strip-button');
        return JSON.stringify([getComputedStyle(box).color, getComputedStyle(box).backgroundColor, getComputedStyle(button).color, getComputedStyle(button).backgroundColor]);
      })()"
    page$wait_until(sprintf(
      "(() => { const c = JSON.parse(%s); return c[0] === c[2] && c[1] === c[3]; })()",
      colours
    ))
    page$close_all()
  })
})

# Each layer adds itself to the engine's global with `Hovercraft.register()`, so it needs the engine's script before it.
describe("a layer's script", {
  script_of <- function(path) system.file(path, package = "hovercraft")

  it("says so and leaves itself out, without an error, when the engine is not on the page", {
    layers <- c(
      "disabled/disabled.js",
      "more/more.js",
      "pin/pin.js",
      "pulse/pulse.js",
      "runtime/shiny.js",
      "table/table.js",
      "runtime/runtime.js"
    )
    scripts <- lapply(layers, function(path) htmltools::tags$script(src = paste0("file://", script_of(path))))
    page <- local_page(
      page_file(
        # The runtime script reads its names from this meta, so it has them when it loads.
        htmltools::tags$meta(name = "hc-config", content = meta_value(runtime_config())),
        scripts
      ),
      warnings = TRUE
    )
    page$wait_until("document.readyState === 'complete'")
    expect_identical(page$evaluate("window.Hovercraft === undefined"), TRUE)
    said <- page$warnings()
    expect_length(said, length(layers))
    expect_true(all(grepl("needs the hovercraft tip engine", said, fixed = TRUE)))
    expect_identical(page$problems(), character())
  })

  it("is added once: a second copy of the script on the page stops at its guard", {
    count_observers <- paste(
      "window.observing = 0;",
      "const observe = MutationObserver.prototype.observe;",
      "MutationObserver.prototype.observe = function (...args) { window.observing += 1; return observe.apply(this, args); };"
    )
    page <- local_page(
      page_file(
        use_hovercraft(),
        tip_on(htmltools::tags$button(id = "one", "One"), "Text", pin = TRUE, more = "Long", id = "one")
      ),
      init = count_observers
    )
    page$wait_until(
      "document.readyState === 'complete' && ['runtime', 'pins', 'more'].every((m) => window.Hovercraft?.[m] !== undefined)"
    )
    page$evaluate("window.first = { runtime: Hovercraft.runtime, pins: Hovercraft.pins, more: Hovercraft.more }; 0")
    before <- page$evaluate("window.observing")
    for (path in c("runtime/runtime.js", "pin/pin.js", "more/more.js")) {
      page$evaluate(sprintf(
        "(() => { const s = document.createElement('script'); s.src = 'file://%s'; s.onload = () => { window.loaded = (window.loaded ?? 0) + 1; }; document.head.appendChild(s); })()",
        script_of(path)
      ))
    }
    page$wait_until("window.loaded === 3")
    # Without a guard `register()` throws on the second copy before it can add an observer, so the count would not move:
    # `page$problems()` at the end is what fails then, and the count shows no layer installed anything twice.
    expect_identical(page$evaluate("window.observing"), before)
    expect_identical(
      page$evaluate(
        "Hovercraft.runtime === window.first.runtime && Hovercraft.pins === window.first.pins && Hovercraft.more === window.first.more"
      ),
      TRUE
    )
    expect_identical(page$problems(), character())
  })
})
