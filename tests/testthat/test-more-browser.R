skip_if_no_browser()

# Browser tests for #57: tip_on(more = tip_more(on = )) and tip_spec(more = tip_more(on = )), on the engine's own moments
# (pin and hover). The button is tested in test-more-button-browser.R.
# Covers pin mode, hover mode, table cells, smooth growth, arrow/position/edge/375px, reduced motion,
# light/dark/presets typography match, never covering the trigger, and preserving keyboard focus.
describe("tip_on(more = tip_more(on = )) and tip_spec(more = tip_more(on = )) in a browser", {
  has_dt <- requireNamespace("DT", quietly = TRUE)
  app <- start_app(
    function(has_dt) {
      scores <- data.frame(
        team = c("Owls", "Foxes"),
        wins = c(7, 5),
        detail = c("Won last four games away", "Strong home record"),
        stringsAsFactors = FALSE
      )

      # A span that looks like a button: `pin = "click"` is for a tag with no control of its own to click, so it has no
      # `role = "button"` (the engine, and `tip_on()`, take that role for a control).
      pinnable_span <- function(id, label) {
        htmltools::tags$span(id = id, class = "btn btn-default", tabindex = "0", label)
      }

      long_tpl <- tip_template(
        body = tip_fields(Owner = "{{ owner }}", Records = "{{ n | number:0 }}"),
        foot = tip_text("Updated: {{ when }}")
      )

      ui <- shiny::fluidPage(
        tip_define(
          short_tpl = tip_template(tip_title("{{ label }}"), tip_text("{{ brief }}"))
        ),
        shiny::tags$div(
          style = "padding: 40px 24px; display: flex; flex-wrap: wrap; gap: 16px; align-items: center;",
          tip_on(
            pinnable_span("pin_btn", "Pin me"),
            template = "short_tpl",
            record = list(
              label = "ADAE",
              brief = "Adverse events summary",
              owner = "Biostats",
              n = 1420,
              when = "Today"
            ),
            more = tip_more(long_tpl, on = "pin"),
            id = "pin_tip",
            pin = "click",
            style = "modern"
          ),
          tip_on(
            shiny::actionButton("hover_btn", "Hover me"),
            "Short hover summary",
            more = tip_more("Detailed hover notes for **{{ team }}** ({{ wins | number:0 }} wins).", on = "hover"),
            record = list(team = "Owls", wins = 7),
            id = "hover_tip",
            style = "sober"
          ),
          tip_on(
            pinnable_span("edge_btn", "Edge"),
            "Near edge short",
            more = tip_more(
              "Much longer detail block that must stay inside the viewport without covering the button.",
              on = "pin"
            ),
            id = "edge_tip",
            pin = "click",
            style = "lively",
            placement = "bottom"
          ) |>
            htmltools::tagAppendAttributes(style = "position: fixed; right: 12px; bottom: 16px;")
        ),
        if (has_dt) {
          shiny::tags$div(
            style = "margin-top: 24px; max-width: 520px;",
            DT::DTOutput("tbl")
          )
        }
      )

      server <- function(input, output, session) {
        if (has_dt) {
          output$tbl <- DT::renderDT({
            DT::datatable(scores, rownames = FALSE, options = list(dom = "t")) |>
              tip_table(
                cells = list(
                  team = tip_spec(
                    "**{{ team }}**",
                    more = tip_more("Detail: {{ detail }} ({{ wins | number:0 }} wins)", on = "hover"),
                    marker = "corner"
                  )
                ),
                id = "scores_tbl"
              )
          })
        }
      }

      shiny::shinyApp(ui, server)
    },
    has_dt = has_dt
  )
  url <- app$url
  page <- local_page(url, environment())
  css <- engine_names()$css

  it("starts and connects", {
    expect_true(app$proc$is_alive())
    expect_true(page$wait_connected())
  })

  it("shows short form with cue on hover, then expands smoothly on pin without covering control or stealing focus", {
    page$hover("#pin_btn")
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not(.%s-pin):not([hidden])') !== null", css, css)))
    short_info <- jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => {
        const t = document.querySelector('.%s:not(.%s-pin):not([hidden])');
        const r = t.getBoundingClientRect();
        const cs = getComputedStyle(t);
        return JSON.stringify({
          text: t.textContent,
          hasCue: Boolean(t.querySelector('.%s-cue')),
          height: r.height,
          font: cs.fontFamily
        });
      })()",
      css,
      css,
      css
    )))
    expect_match(short_info$text, "Adverse events summary", fixed = TRUE)
    expect_no_match(short_info$text, "Biostats", fixed = TRUE)
    expect_true(short_info$hasCue)

    # Focus the button first so we verify keyboard focus stays on #pin_btn when pinning.
    page$evaluate("document.getElementById('pin_btn').focus()")
    page$click("#pin_btn", wait = 0)
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s.%s-pin:not([hidden])')?.textContent?.includes('Biostats')",
      css,
      css
    )))
    # Wait for growth animation to settle.
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s.%s-pin:not([hidden])')?.getAnimations?.().length === 0",
      css,
      css
    )))

    pin_info <- jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => {
        const b = document.getElementById('pin_btn').getBoundingClientRect();
        const t = document.querySelector('.%s.%s-pin:not([hidden])');
        const r = t.getBoundingClientRect();
        const cs = getComputedStyle(t);
        const overlaps = !(r.right <= b.left || r.left >= b.right || r.bottom <= b.top || r.top >= b.bottom);
        return JSON.stringify({
          text: t.textContent,
          height: r.height,
          font: cs.fontFamily,
          hasArrow: t.hasAttribute('data-arrow'),
          overlaps: overlaps,
          activeId: document.activeElement?.id ?? ''
        });
      })()",
      css,
      css
    )))
    expect_match(pin_info$text, "Biostats", fixed = TRUE)
    expect_match(pin_info$text, "Updated: Today", fixed = TRUE)
    expect_gt(pin_info$height, short_info$height)
    expect_identical(pin_info$font, short_info$font)
    expect_true(pin_info$hasArrow)
    expect_false(pin_info$overlaps)
    expect_identical(pin_info$activeId, "pin_btn")

    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("shows short and long form together on hover with tip_more(on = 'hover'), with matching typography", {
    page$hover("#hover_btn")
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s:not([hidden]) .%s-more') !== null",
      css,
      css
    )))
    info <- jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => {
        const t = document.querySelector('.%s:not([hidden])');
        const m = t.querySelector('.%s-more');
        return JSON.stringify({
          text: t.textContent,
          tipFont: getComputedStyle(t).fontFamily,
          moreFont: getComputedStyle(m).fontFamily
        });
      })()",
      css,
      css
    )))
    expect_match(info$text, "Short hover summary", fixed = TRUE)
    expect_match(info$text, "Detailed hover notes for Owls (7 wins).", fixed = TRUE)
    expect_identical(info$tipFont, info$moreFont)
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("works on a DT table cell with tip_spec(more = tip_more(on = 'hover'))", {
    skip_if_not(has_dt, "DT not installed")
    expect_true(page$wait_until("document.querySelector('#tbl tbody td') !== null"))
    page$hover("#tbl tbody tr:first-child td:first-child")
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s:not([hidden]) .%s-more')?.textContent?.includes('Won last four games away')",
      css,
      css
    )))
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("keeps a pinned long tip inside the viewport near the bottom-right edge without covering its button", {
    page$click("#edge_btn", wait = 0)
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s.%s-pin:not([hidden])')?.textContent?.includes('Much longer detail')",
      css,
      css
    )))
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s.%s-pin:not([hidden])')?.getAnimations?.().length === 0",
      css,
      css
    )))
    edge <- jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => {
        const b = document.getElementById('edge_btn').getBoundingClientRect();
        const t = document.querySelector('.%s.%s-pin:not([hidden])');
        const r = t.getBoundingClientRect();
        const overlaps = !(r.right <= b.left || r.left >= b.right || r.bottom <= b.top || r.top >= b.bottom);
        return JSON.stringify({
          inBounds: r.left >= 0 && r.top >= 0 && r.right <= window.innerWidth && r.bottom <= window.innerHeight,
          overlaps: overlaps
        });
      })()",
      css,
      css
    )))
    expect_true(edge$inBounds)
    expect_false(edge$overlaps)
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("clips the pinned box while it grows, marks where the long form starts, and lets the clip go", {
    page$hover("#pin_btn")
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not(.%s-pin):not([hidden])') !== null", css, css)))
    # Sample the box every few milliseconds from the click on: while it grows, nothing may draw outside it.
    page$evaluate(sprintf(
      paste0(
        "window.__samples = []; window.__sampler = setInterval(() => {",
        " const b = document.querySelector('.%s.%s-pin:not([hidden])'); if (!b) return;",
        " window.__samples.push([b.getAnimations().length, getComputedStyle(b).overflow]); }, 4)"
      ),
      css,
      css
    ))
    page$click("#pin_btn", wait = 0)
    pin <- sprintf("document.querySelector('.%s.%s-pin:not([hidden])')", css, css)
    expect_true(page$wait_until(paste0(pin, "?.getAnimations?.().length === 0")))
    # The layer lets the clip go after the animations end, not in the same frame: wait for it before reading.
    expect_true(page$wait_until(paste0(pin, "?.style.overflow === ''")))
    samples <- jsonlite::fromJSON(page$evaluate("clearInterval(window.__sampler); JSON.stringify(window.__samples)"))
    growing <- samples[as.integer(samples[, 1]) > 0, , drop = FALSE]
    expect_gt(nrow(growing), 0L)
    expect_true(all(growing[, 2] == "clip"))
    expect_identical(page$evaluate(paste0(pin, ".style.overflow")), "")
    expect_false(identical(page$evaluate(sprintf("getComputedStyle(%s).overflow", pin)), "clip"))
    # The long form starts at its first block, whatever the number of blocks the short form has.
    expect_identical(page$evaluate(paste0(pin, ".querySelectorAll('.hc-long-first').length")), 1L)
    expect_match(page$evaluate(paste0(pin, ".querySelector('.hc-long-first').textContent")), "Biostats", fixed = TRUE)
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("keeps a pinned bottom sheet from scrolling for a few pixels, with its last line off the bottom edge", {
    page$resize(375, 700)
    page$hover("#pin_btn")
    page$click("#pin_btn", wait = 0)
    sheet <- sprintf("document.querySelector('.%s.%s-pin[data-side=\"sheet\"]:not([hidden])')", css, css)
    expect_true(page$wait_until(paste0(sheet, " !== null")))
    expect_true(page$wait_until(paste0(sheet, ".getAnimations().length === 0")))
    got <- jsonlite::fromJSON(page$evaluate(
      sprintf(
        "(() => { const b = %s; const last = b.lastElementChild.getBoundingClientRect();",
        sheet
      ) |>
        paste0(
          " return JSON.stringify({ scroll: b.scrollHeight, client: b.clientHeight,",
          " gap: Math.round(b.getBoundingClientRect().bottom - last.bottom) }); })()"
        )
    ))
    expect_lte(got$scroll, got$client)
    expect_gte(got$gap, 8)
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
    page$resize(900, 700)
  })

  it("respects prefers-reduced-motion: reduce (no growth animation)", {
    page$emulate("prefers-reduced-motion", "reduce")
    page$hover("#pin_btn")
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not(.%s-pin):not([hidden])') !== null", css, css)))
    # The 80 ms fade can be over by the time the page is read after the pin: record the animations the pin box is given
    # as they start (the frames' properties and the duration), from before the click.
    page$evaluate(sprintf(
      paste0(
        "window.__animate = Element.prototype.animate; window.__fades = [];",
        " Element.prototype.animate = function (frames, options) {",
        "   if (this.classList.contains('%s-pin')) {",
        "     const keys = [...new Set((Array.isArray(frames) ? frames : [frames]).flatMap(Object.keys))]",
        "       .filter((k) => !['offset', 'computedOffset', 'easing', 'composite'].includes(k)).join();",
        "     window.__fades.push([keys, options?.duration]);",
        "   }",
        "   return window.__animate.call(this, frames, options);",
        " }; 0"
      ),
      css
    ))
    withr::defer(page$evaluate("Element.prototype.animate = window.__animate ?? Element.prototype.animate; 0"))
    page$click_now("#pin_btn")
    expect_true(page$wait_pinned())
    # A short fade is all that reduced motion keeps: one animation, of opacity only, 80 ms.
    expect_identical(page$evaluate("JSON.stringify(window.__fades)"), "[[\"opacity\",80]]")
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
    page$emulate("prefers-reduced-motion", "no-preference")
  })

  it("leaves the console without errors", {
    expect_identical(page$problems(), character())
  })
})

# The cue is the engine's line in a hint whose tip can pin (#432). Each item beside one with `cue = FALSE` shows it, so
# the test cannot pass because the engine draws none.
describe("tip_more(cue = FALSE) in a browser", {
  css <- engine_names()$css
  tipped <- function(id, ...) {
    tip_on(
      htmltools::tags$button(id = id, id),
      "Short words",
      id = paste0(id, "_tip"),
      pin = TRUE,
      more = tip_more("Long words", ...)
    )
  }
  # The long form on show holds something to press, so its hint has the cue "More".
  code <- tip_template(tip_code("query", copy = TRUE))
  hovered <- function(id, ...) {
    tip_on(
      htmltools::tags$button(id = id, id),
      "Short words",
      id = paste0(id, "_tip"),
      pin = TRUE,
      record = list(query = "x <- 1"),
      more = tip_more(code, on = "hover", ...)
    )
  }
  table <- function(id, ...) {
    skip_if_not_installed("DT")
    tip_table(
      DT::datatable(data.frame(team = "Owls"), rownames = FALSE, options = list(dom = "t"), elementId = id),
      rows = tip_spec("{{ team }}", more = tip_more("Long words", on = "pin", ...), pin = TRUE),
      id = paste0(id, "_tips")
    )
  }
  page <- local_page(
    page_file(
      use_hovercraft(),
      tipped("usual", on = "pin"),
      tipped("without", on = "pin", cue = FALSE),
      hovered("open"),
      hovered("open_without", cue = FALSE),
      # A tag with no cue around two tips of their own: the engine reads the nearest value above.
      tip_on(
        htmltools::tags$div(
          tipped("inside", on = "pin"),
          tipped("inside_with", on = "pin", cue = TRUE),
          tabindex = "0"
        ),
        "Around words",
        more = tip_more("Long around words", cue = FALSE)
      ),
      table("rows_usual"),
      table("rows_without", cue = FALSE)
    ),
    environment()
  )
  # The words of the cue in the open hint, or "" with none.
  cue_of <- function(target) {
    page$hover(target)
    page$evaluate(sprintf(
      "document.querySelector('.%1$s:not(.%1$s-pin):not([hidden]) .%1$s-cue')?.textContent ?? ''",
      css
    ))
  }

  it("leaves the line out of the hint of a tag, and the pinned tip still has the long form", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    expect_identical(cue_of("#usual"), label_defaults()[["more_pinned"]])
    expect_identical(cue_of("#without"), "")
    page$press("p", wait = 0)
    expect_true(page$wait_pinned())
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%s-pin:not([hidden])')?.textContent.includes('Long words')",
      css
    )))
    page$press("Escape", wait = 0)
    expect_true(page$wait_unpinned())
  })

  it("reaches the tips inside the tag too, unless they set cue = TRUE", {
    expect_identical(cue_of("#inside"), "")
    expect_identical(cue_of("#inside_with"), label_defaults()[["more_pinned"]])
  })

  it("leaves it out of a hint that shows the long form with something to press in it", {
    expect_identical(cue_of("#open"), label_defaults()[["more"]])
    expect_identical(cue_of("#open_without"), "")
  })

  it("leaves it out of the hint of a table's row", {
    expect_true(page$wait_until("document.querySelectorAll('table.dataTable tbody td').length === 2"))
    expect_identical(cue_of("#rows_usual tbody td"), label_defaults()[["more_pinned"]])
    expect_identical(cue_of("#rows_without tbody td"), "")
    expect_identical(page$problems(), character())
  })
})

# tip_style(more_height = ) (#432): how tall the long form of a hint grows before it scrolls.
describe("tip_style(more_height = ) in a browser", {
  # Longer than the tallest height asked for here, so every long form is as tall as its setting lets it be.
  long <- paste(rep("One more line of the long form, with a few more words in it.", 40), collapse = "\n\n")
  item <- function(id, left, style = NULL) {
    place(
      tip_on(
        htmltools::tags$button(id = id, type = "button", id),
        "Short",
        more = tip_more(long, on = "hover"),
        placement = "bottom",
        style = style
      ),
      sprintf("top: 20px; left: %dpx;", left)
    )
  }
  table <- if (requireNamespace("DT", quietly = TRUE)) {
    place(
      tip_table(
        DT::datatable(data.frame(team = "Owls"), rownames = FALSE, options = list(dom = "t"), width = 200),
        rows = tip_spec("{{ team }}", more = tip_more(long, on = "hover")),
        style = tip_style(more_height = 140),
        id = "tall"
      ),
      "top: 20px; left: 640px;"
    )
  }
  page <- local_page(
    page_file(
      use_hovercraft(style = tip_style(more_height = 200)),
      item("from-page", 20L),
      item("taller", 180L, tip_style(more_height = 480)),
      item("with-preset", 340L, tip_style("modern", more_height = 160)),
      table
    ),
    environment()
  )
  height <- function(selector) {
    page$hover(selector)
    long_form <- sprintf(".%1$s:not([hidden]) .%1$s-more", engine_names()$css)
    expect_true(page$wait_until(sprintf("document.querySelector('%s') !== null", long_form)))
    # The height of the words' own area: the engine adds a small padding and a line above it.
    got <- jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const m = document.querySelector('%s');",
        " return JSON.stringify([Number.parseFloat(getComputedStyle(m).height), m.clientHeight, m.scrollHeight]); })()"
      ),
      long_form
    )))
    # There is more of it, to scroll to.
    expect_gt(got[[3]], got[[2]])
    got[[1]]
  }

  it("sets the height for a page, and a tag's own beats it, beside a preset too", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    expect_equal(height("#from-page"), 200)
    expect_equal(height("#taller"), 480)
    expect_equal(height("#with-preset"), 160)
  })

  it("sets it for the rows of a table", {
    skip_if_not_installed("DT")
    expect_equal(height("table.dataTable tbody tr:nth-child(1) td:nth-child(1)"), 140)
    expect_identical(page$problems(), character())
  })
})
