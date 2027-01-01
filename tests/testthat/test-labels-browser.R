skip_if_no_browser()

# labels = on use_hovercraft() and tip_on(): the words the tip shows itself change on the page, on one tip and on
# what is inside a tagged scope, and the nearest words win, key by key. The words of the engine ("Close", "More when
# pinned") and of hovercraft's own script ("More", "Less") are one set of keys.
describe("labels = changes the words a tip shows itself", {
  page <- local_app(function() {
    row <- function(id, label) {
      focusable(label, id, width = "18rem")
    }
    long <- tip_more("Long words.", on = "pin")
    snippet <- tip_define(
      snippet = tip_template(tip_title("{{ label }}"), tip_text("Query used"), tip_code("sql", copy = TRUE))
    )
    ui <- bslib::page_fluid(
      # Two calls: the words add up, and a key that both give takes the later one ("close").
      use_hovercraft(
        labels = c(close = "Schliessen (first)", more_pinned = "Mehr, wenn angeheftet (page)", copy = "Kopieren (page)")
      ),
      use_hovercraft(
        labels = c(
          close = "Schliessen (page)",
          pin = "Anheften (page)",
          copied = "Kopiert (page)",
          copy_failed = "Kopieren ging nicht (page)",
          not_available = "Nicht verfuegbar (page):"
        )
      ),
      snippet,
      htmltools::tags$div(
        style = "padding: 30px 20px; display: flex; flex-direction: column; gap: 22px; align-items: flex-start",
        tip_on(row("r_page", "Page words"), "Short.", id = "t_page", pin = TRUE, more = long),
        tip_on(
          row("r_own", "Own words"),
          "Short.",
          id = "t_own",
          pin = TRUE,
          more = long,
          labels = c(close = "Zu (own)", more_pinned = "Mehr (own)", pin = "Fix (own)")
        ),
        tip_on(
          htmltools::tags$div(
            id = "scope",
            tabindex = "0",
            class = "p-2 border",
            style = "width: 20rem",
            htmltools::tags$div("Scope"),
            htmltools::tags$div(
              style = "display: flex; flex-direction: column; gap: 14px",
              tip_on(row("r_in", "Inside the scope"), "Short.", id = "t_in", pin = TRUE, more = long),
              tip_on(
                row("r_deep", "Deeper scope"),
                "Short.",
                id = "t_deep",
                pin = TRUE,
                more = long,
                labels = c(close = "Tief zu (deep)")
              )
            )
          ),
          "The scope's own tip.",
          labels = c(close = "Aussen zu (scope)", pin = "Aussen fix (scope)")
        ),
        tip_on(
          row("r_code", "Code"),
          template = "snippet",
          record = list(label = "Query", sql = "select 1"),
          id = "t_code",
          pin = TRUE
        ),
        tip_on(
          htmltools::tags$button("Run", id = "run", disabled = NA),
          "Runs it",
          when_disabled = "Pick data first",
          labels = c(not_available = "Nicht verfuegbar (control):")
        ),
        tip_on(
          htmltools::tags$button("Run too", id = "run_page", disabled = NA),
          "Runs it too",
          when_disabled = "Pick data first"
        ),
        tip_on(
          row("r_btn", "Buttons"),
          "Short.",
          more = "Long words.",
          labels = c(more = "Mehr (tag)", less = "Weniger (tag)")
        ),
        tip_on(
          row("r_btn_own", "Buttons, own"),
          "Short.",
          more = tip_more("Long words.", label = c(more = "Show (more)")),
          labels = c(more = "Mehr (tag)", less = "Weniger (tag)")
        )
      )
    )
    # A server function whose whole body is `NULL` ends every session at once ("could not find function server"), so the
    # page connects for an instant and the test only passed when its check happened to run in that instant.
    server <- function(input, output, session) invisible()
    shiny::shinyApp(ui, server)
  })
  css <- engine_names()$css
  # What the reader meets on an item: the name of the pin button and the cue under the short tip, with the keyboard on
  # the item, then the name of the close button of the pinned tip.
  met <- function(id) {
    page$blur()
    page$focus(sprintf("#%s", id))
    page$wait_for(hint_css())
    page$wait_pin_button()
    page$settle()
    hint <- page$read(sprintf(
      "{ pin: document.querySelector('.hc-tip-handle').getAttribute('aria-label'), cue: document.querySelector('%s .%s-cue')?.textContent ?? '' }",
      hint_css(),
      css
    ))
    page$press("p", wait = 0)
    page$wait_pinned()
    close <- page$attr(sprintf("%s .%s-close", pin_css(), css), "aria-label")
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$blur()
    page$settle()
    list(pin = hint$pin, cue = hint$cue, close = close)
  }
  button <- function(id) {
    page$blur()
    page$focus(sprintf("#%s", id))
    page$wait_for(".hc-more-strip-button")
    page$settle()
    before <- page$text(".hc-more-strip-button")
    page$press("m", wait = 0)
    page$wait_attr(".hc-more-strip-button", "aria-expanded", "true")
    after <- page$text(".hc-more-strip-button")
    page$press("Escape", wait = 0)
    page$blur()
    page$wait_closed()
    list(before = before, after = after)
  }

  it("lets a tip inside a scope take the scope's words, key by key, over the page's", {
    got <- met("r_in")
    expect_identical(got$pin, "Aussen fix (scope)")
    expect_identical(got$close, "Aussen zu (scope)")
    # A key the scope leaves out comes from the page.
    expect_identical(got$cue, "Mehr, wenn angeheftet (page)")
  })

  it("changes the words of the Copy button and of what it says after a copy, ok or not", {
    page$blur()
    page$focus("#r_code")
    page$wait_for(hint_css())
    page$press("p", wait = 0)
    copy_button <- sprintf("%s .%s-copy", pin_css(), css)
    status <- sprintf("%s .%s-status", pin_css(), css)
    page$wait_for(copy_button)
    expect_identical(page$text(copy_button), "Kopieren (page)")
    # A browser page cannot always reach the clipboard: both outcomes are made here, so each word is read.
    page$evaluate(
      "Object.defineProperty(window, 'isSecureContext', { value: false }); window.execOk = true; document.execCommand = () => window.execOk"
    )
    page$click_now(copy_button)
    page$wait_text(status, is = "Kopiert (page)")
    page$evaluate("window.execOk = false")
    page$click_now(copy_button)
    page$wait_text(status, is = "Kopieren ging nicht (page)")
    page$press("Escape", wait = 0)
    page$wait_unpinned()
    page$blur()
  })

  it("changes the reason's lead-in of a disabled control, on the control's own words or the page's", {
    wrapper <- function(id) sprintf("document.getElementById('%s').closest('.%s')", id, disabled_class())
    for (case in list(
      list(id = "run", words = "Nicht verfuegbar (control): Pick data first"),
      list(id = "run_page", words = "Nicht verfuegbar (page): Pick data first")
    )) {
      page$blur()
      page$evaluate(sprintf("%s.focus(); 0", wrapper(case$id)))
      page$wait_open()
      expect_identical(page$shown(), case$words)
      page$press("Escape", wait = 0)
      page$wait_closed()
    }
  })

  it("changes the words of the More and Less buttons, and tip_more(label =) beats labels =", {
    words <- button("r_btn")
    expect_identical(words$before, "Mehr (tag)")
    expect_identical(words$after, "Weniger (tag)")
    words <- button("r_btn_own")
    expect_identical(words$before, "Show (more)")
    expect_identical(words$after, "Weniger (tag)")
  })
})
