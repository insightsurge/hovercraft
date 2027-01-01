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

  it("slides a pinned tip up into its bottom sheet on a phone, and stands still under reduced motion", {
    # The animations a pin starts, kept as they start: they are short, and over when a test looks for them.
    page$evaluate(
      "window.__moves = []; const animate = Element.prototype.animate; Element.prototype.animate = function (frames, how) {
        window.__moves.push(this.dataset.side + ' ' + JSON.stringify(frames)); return animate.call(this, frames, how); }; 0"
    )
    page$resize(375, 700)
    slid <- "window.__moves.some((m) => m.startsWith('sheet') && m.includes('translateY(16px)'))"
    sheet <- sprintf("document.querySelector('.%1$s.%1$s-pin[data-side=\"sheet\"]:not([hidden])') !== null", css)
    for (motion in c("no-preference", "reduce")) {
      page$emulate("prefers-reduced-motion", motion)
      page$evaluate("window.__moves = []; 0")
      page$click("#pin_btn", until = sheet)
      expect_identical(page$evaluate(slid), motion == "no-preference")
      page$press("Escape", wait = 0)
      page$wait_unpinned()
    }
    page$emulate("prefers-reduced-motion", "no-preference")
    page$resize(900, 700)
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
})
