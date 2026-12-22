skip_if_no_browser()

# End-to-end Shiny browser tests for tip_output(output, keep_alive = TRUE):
# - plot, DT and reactable outputs rendered inside tips
# - keep_alive = TRUE parks the output (no recomputation on reopen; refreshes when inputs change while parked)
# - keep_alive = FALSE unbinds and destroys the output on close
# - shinycssloaders loader compatibility (no clash with hovercraft placeholder)
# - loading (async via promises/later), error with Retry button, and empty states
# - bindCache() on both renderUI(tip_on(...)) and renderText/renderPlot outputs
describe("tip_output() in a live Shiny app", {
  has_dt <- requireNamespace("DT", quietly = TRUE)
  has_rt <- requireNamespace("reactable", quietly = TRUE)
  has_spin <- requireNamespace("shinycssloaders", quietly = TRUE)
  has_promises <- requireNamespace("promises", quietly = TRUE) && requireNamespace("later", quietly = TRUE)

  app <- start_app(
    function(has_dt, has_rt, has_spin, has_promises) {
      counts <- new.env(parent = emptyenv())
      counts$alive <- 0L
      counts$dead <- 0L
      counts$err_tries <- 0L
      counts$cached_plot <- 0L

      spin_tag <- if (has_spin) {
        shinycssloaders::withSpinner(shiny::textOutput("spin_out"))
      } else {
        shiny::textOutput("spin_out")
      }

      ui <- shiny::fluidPage(
        tip_define(
          alive_tpl = tip_template(tip_title("{{ label }}"), tip_output("alive_out", keep_alive = TRUE)),
          dead_tpl = tip_template(tip_title("{{ label }}"), tip_output("dead_out", keep_alive = FALSE)),
          plot_tpl = tip_template(
            tip_title("{{ label }}"),
            tip_output(shiny::plotOutput("plot_out", height = "200px"))
          ),
          dt_tpl = tip_template(tip_title("{{ label }}"), tip_output("dt_out")),
          rt_tpl = tip_template(tip_title("{{ label }}"), tip_output("rt_out")),
          spin_tpl = tip_template(tip_title("{{ label }}"), tip_output(spin_tag)),
          async_tpl = tip_template(tip_title("{{ label }}"), tip_output("async_out")),
          err_tpl = tip_template(tip_title("{{ label }}"), tip_output("err_out")),
          empty_tpl = tip_template(tip_title("{{ label }}"), tip_output("empty_out")),
          cache_tpl = tip_template(tip_title("{{ label }}"), tip_output("cached_out"))
        ),
        shiny::tags$div(
          hidden = NA,
          shiny::textOutput("alive_out"),
          shiny::textOutput("dead_out"),
          if (has_dt) DT::DTOutput("dt_out") else shiny::textOutput("dt_out"),
          if (has_rt) reactable::reactableOutput("rt_out") else shiny::textOutput("rt_out"),
          shiny::textOutput("async_out"),
          shiny::textOutput("err_out"),
          shiny::textOutput("empty_out"),
          shiny::textOutput("cached_out")
        ),
        shiny::actionButton("bump", "Bump"),
        shiny::actionButton("park_btn", "Neutral"),
        tip_on(
          shiny::actionButton("btn_alive", "Alive"),
          template = "alive_tpl",
          record = list(label = "Alive"),
          id = "btn_alive"
        ),
        tip_on(
          shiny::actionButton("btn_dead", "Dead"),
          template = "dead_tpl",
          record = list(label = "Dead"),
          id = "btn_dead"
        ),
        tip_on(
          shiny::actionButton("btn_plot", "Plot"),
          template = "plot_tpl",
          record = list(label = "Plot"),
          id = "btn_plot"
        ),
        tip_on(shiny::actionButton("btn_dt", "DT"), template = "dt_tpl", record = list(label = "DT"), id = "btn_dt"),
        tip_on(shiny::actionButton("btn_rt", "RT"), template = "rt_tpl", record = list(label = "RT"), id = "btn_rt"),
        tip_on(
          shiny::actionButton("btn_spin", "Spin"),
          template = "spin_tpl",
          record = list(label = "Spin"),
          id = "btn_spin"
        ),
        tip_on(
          shiny::actionButton("btn_async", "Async"),
          template = "async_tpl",
          record = list(label = "Async"),
          id = "btn_async"
        ),
        tip_on(
          shiny::actionButton("btn_err", "Err"),
          template = "err_tpl",
          record = list(label = "Err"),
          id = "btn_err"
        ),
        tip_on(
          shiny::actionButton("btn_empty", "Empty"),
          template = "empty_tpl",
          record = list(label = "Empty"),
          id = "btn_empty"
        ),
        shiny::uiOutput("cached_ui"),
        shiny::verbatimTextOutput("alive_count"),
        shiny::verbatimTextOutput("dead_count")
      )

      server <- function(input, output, session) {
        bump <- shiny::reactiveVal(1L)
        shiny::observeEvent(input$bump, bump(bump() + 1L))

        output$alive_out <- shiny::renderText({
          val <- bump()
          counts$alive <- counts$alive + 1L
          paste0("alive-v", val, "-n", counts$alive)
        })
        output$alive_count <- shiny::renderText(as.character(counts$alive))

        output$dead_out <- shiny::renderText({
          counts$dead <- counts$dead + 1L
          paste0("dead-n", counts$dead)
        })
        output$dead_count <- shiny::renderText(as.character(counts$dead))

        output$plot_out <- shiny::renderPlot({
          graphics::par(mar = c(3, 3, 2, 1))
          graphics::plot(1:5, 1:5, main = "Tip Plot")
        })

        output$dt_out <- if (has_dt) {
          DT::renderDT(DT::datatable(data.frame(Team = c("Owls", "Foxes"), Wins = c(7, 5)), options = list(dom = "t")))
        } else {
          shiny::renderText("no-dt")
        }

        output$rt_out <- if (has_rt) {
          reactable::renderReactable(reactable::reactable(data.frame(Team = c("Owls", "Foxes"), Wins = c(7, 5))))
        } else {
          shiny::renderText("no-rt")
        }

        output$spin_out <- shiny::renderText({
          Sys.sleep(0.25) # a slow render on purpose: the output must stay busy for a moment (this sleeps in the app, not the test)
          "spin-ready"
        })

        output$async_out <- shiny::renderText({
          if (has_promises) {
            promises::promise(function(resolve, reject) {
              later::later(function() resolve("async-done"), delay = 0.6)
            })
          } else {
            "async-done"
          }
        })

        output$err_out <- shiny::renderText({
          input$err_out_retry
          counts$err_tries <- counts$err_tries + 1L
          if (counts$err_tries == 1L) {
            stop("Simulated server failure")
          }
          paste0("recovered-try-", counts$err_tries)
        })

        output$empty_out <- shiny::renderText("")

        output$cached_ui <- shiny::renderUI({
          tip_on(
            shiny::actionButton("btn_cache", "Cached"),
            template = "cache_tpl",
            record = list(label = "Cached"),
            id = "btn_cache"
          )
        }) |>
          shiny::bindCache("static-key")

        output$cached_out <- shiny::renderText({
          counts$cached_plot <- counts$cached_plot + 1L
          paste0("cached-n", counts$cached_plot)
        }) |>
          shiny::bindCache("static-out-key")
      }

      shiny::shinyApp(ui, server)
    },
    has_dt = has_dt,
    has_rt = has_rt,
    has_spin = has_spin,
    has_promises = has_promises
  )
  url <- app$url
  page <- local_page(url, environment())
  css <- engine_names()$css

  close_tip <- function() {
    page$press("Escape", wait = 0)
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not([hidden])') === null", css)))
  }

  it("starts and connects", {
    expect_true(app$proc$is_alive())
    expect_true(page$wait_connected())
  })

  it("renders a plot inside a tip", {
    page$hover("#btn_plot")
    expect_true(page$wait_until(
      "Boolean(document.querySelector('.hc-tip:not([hidden]) #plot_out img')?.getAttribute('src'))"
    ))
    close_tip()
  })

  it("renders a DT table inside a tip", {
    skip_if_not(has_dt, "DT not installed")
    page$hover("#btn_dt")
    expect_true(page$wait_until(
      "Boolean(document.querySelector('.hc-tip:not([hidden]) #dt_out table'))"
    ))
    expect_match(page$evaluate("document.querySelector('.hc-tip:not([hidden]) #dt_out').textContent"), "Owls")
    close_tip()
  })

  it("renders a reactable table inside a tip", {
    skip_if_not(has_rt, "reactable not installed")
    page$hover("#btn_rt")
    expect_true(page$wait_until(
      "Boolean(document.querySelector('.hc-tip:not([hidden]) #rt_out .ReactTable'))"
    ))
    expect_match(page$evaluate("document.querySelector('.hc-tip:not([hidden]) #rt_out').textContent"), "Foxes")
    close_tip()
  })

  it("keep_alive = TRUE parks the output without recomputing on reopen, and refreshes when inputs change while parked", {
    page$hover("#btn_alive")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #alive_out')?.textContent === 'alive-v1-n1'"
    ))
    close_tip()
    # Parked in hidden holder, still bound.
    expect_true(page$evaluate("Boolean(document.querySelector('.hc-output-park[hidden] #alive_out'))"))
    # Reopen without input change: still n1 (not recomputed).
    page$hover("#btn_alive")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #alive_out')?.textContent === 'alive-v1-n1'"
    ))
    close_tip()
    # Change reactive input while parked, then reopen: must refresh to v2!
    page$click_now("#bump")
    page$settle()
    page$hover("#btn_alive")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #alive_out')?.textContent === 'alive-v2-n2'"
    ))
    close_tip()
  })

  it("keep_alive = FALSE unbinds and removes the output from the DOM on close", {
    page$hover("#btn_dead")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #dead_out')?.textContent === 'dead-n1'"
    ))
    close_tip()
    expect_true(page$evaluate("document.getElementById('dead_out') === null"))
    expect_true(page$evaluate("window.Shiny.shinyapp.$bindings['dead_out'] === undefined"))
    # Reopen: shell is restored and bound again.
    page$hover("#btn_dead")
    expect_true(page$wait_until(
      "Boolean(document.querySelector('.hc-tip:not([hidden]) #dead_out')?.textContent?.startsWith('dead-n'))"
    ))
    close_tip()
  })

  it("does not clash with shinycssloaders::withSpinner()", {
    skip_if_not(has_spin, "shinycssloaders not installed")
    page$hover("#btn_spin")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.hasLoader === 'true'"
    ))
    expect_true(page$evaluate(
      "Boolean(document.querySelector('.hc-tip:not([hidden]) .shiny-spinner-output-container'))"
    ))
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #spin_out')?.textContent === 'spin-ready'"
    ))
    close_tip()
  })

  it("shows loading state during an async render, then shows the result", {
    skip_if_not(has_promises, "promises/later not installed")
    page$hover("#btn_async")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.state === 'loading' || document.querySelector('.hc-tip:not([hidden]) #async_out')?.textContent === 'async-done'"
    ))
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #async_out')?.textContent === 'async-done'"
    ))
    expect_identical(
      page$evaluate("document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.state"),
      "ready"
    )
    close_tip()
  })

  it("shows an error state with a Retry button that re-runs and recovers", {
    page$hover("#btn_err")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.state === 'error'"
    ))
    expect_true(page$evaluate(
      "!document.querySelector('.hc-tip:not([hidden]) .hc-output-error').hidden"
    ))
    # Click Retry inside the open tip.
    page$evaluate("document.querySelector('.hc-tip:not([hidden]) .hc-output-retry').click()")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #err_out')?.textContent === 'recovered-try-2'"
    ))
    expect_identical(
      page$evaluate("document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.state"),
      "ready"
    )
    close_tip()
  })

  it("shows an empty state when the output returns empty content", {
    page$hover("#btn_empty")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.state === 'empty'"
    ))
    expect_true(page$evaluate(
      "!document.querySelector('.hc-tip:not([hidden]) .hc-output-empty').hidden"
    ))
    close_tip()
  })

  it("works with bindCache() on both renderUI(tip_on()) and outputs inside tip_output()", {
    expect_true(page$wait_until("document.getElementById('btn_cache') !== null"))
    page$hover("#btn_cache")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #cached_out')?.textContent === 'cached-n1'"
    ))
    close_tip()
  })

  it("leaves the console without errors", {
    expect_identical(page$problems(), character())
  })
})

# The ways a live output goes wrong in ordinary use: a tag that comes after the tip that names it, a Retry that the
# server never reads, one output shared by several items, and a pin that another item's hint takes the output from.
describe("tip_output() in ordinary use", {
  pin_attr <- engine_attribute("pin")
  # While this file exists, the render of the shared output waits: the test holds the "loading" state as long as it needs
  # and then deletes the file, instead of catching a state that lasts a fixed 0.4 s (#175).
  hold_file <- tempfile("hold-render-")
  made <- start_app(
    function(pin_attr, hold_file) {
      pinnable <- function(tag) htmltools::tagAppendAttributes(tag, !!pin_attr := "")
      # The engine's own click pin, written by hand after the tip: `pin = "click"` refuses a button.
      button <- function(id, label, tpl) {
        pinnable(tip_on(
          shiny::actionButton(id, label),
          template = tpl,
          record = list(label = label),
          id = id,
          events = "hint"
        ))
      }
      ui <- shiny::fluidPage(
        # The usual order: the templates first, the output tags after them, nothing hiding them.
        tip_define(
          solo_tpl = tip_template(tip_title("{{ label }}"), tip_output("solo_out")),
          shared_tpl = tip_template(tip_title("{{ label }}"), tip_output("shared_out")),
          quiet_tpl = tip_template(tip_title("{{ label }}"), tip_output("quiet_out"))
        ),
        shiny::textOutput("solo_out"),
        shiny::textOutput("shared_out"),
        shiny::textOutput("quiet_out"),
        button("btn_solo", "Solo", "solo_tpl"),
        button("btn_a", "Item A", "shared_tpl"),
        button("btn_b", "Item B", "shared_tpl"),
        button("btn_quiet", "Quiet", "quiet_tpl")
      )
      server <- function(input, output, session) {
        output$solo_out <- shiny::renderText("solo-ready")
        # One output for several items: the render reads the hint input to learn which item is open.
        open_item <- shiny::reactiveVal("none")
        for (item in c("a", "b")) {
          local({
            key <- item
            shiny::observeEvent(input[[paste0("btn_", key, "_hint")]], {
              if (identical(input[[paste0("btn_", key, "_hint")]]$state, "shown")) open_item(toupper(key))
            })
          })
        }
        output$shared_out <- shiny::renderText({
          item <- open_item()
          # A slow render on the test's say: the output stays busy while the test's hold file exists (the app waits, not
          # the test). The limit keeps a test that failed before it deleted the file from hanging the app.
          release <- Sys.time() + 30
          while (file.exists(hold_file) && Sys.time() < release) {
            Sys.sleep(0.05)
          }
          paste0("shows-item-", item)
        })
        # A render that fails and never reads `input$quiet_out_retry`: Retry cannot make it run again.
        output$quiet_out <- shiny::renderText(stop("boom"))
      }
      shiny::shinyApp(ui, server)
    },
    pin_attr = pin_attr,
    hold_file = hold_file
  )
  page <- local_page(made$url, environment())
  css <- engine_names()$css
  state_of <- "document.querySelector('.hc-tip:not([hidden]) .hc-output')?.dataset.state"
  close_tip <- function() {
    page$press("Escape", wait = 0)
    expect_true(page$wait_until(sprintf("document.querySelector('.%s:not([hidden])') === null", css)))
  }

  it("starts and connects", {
    expect_true(page$wait_connected())
  })

  it("parks an output whose tag comes after the tip that names it, before any tip has opened", {
    expect_true(page$wait_until("Boolean(document.querySelector('.hc-output-park #solo_out'))"))
    expect_true(page$evaluate("document.querySelector('body > #solo_out, .container-fluid > #solo_out') === null"))
    page$hover("#btn_solo")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #solo_out')?.textContent === 'solo-ready'"
    ))
    close_tip()
  })

  it("does not show one item's content under another item, and then shows the new item's", {
    page$hover("#btn_a")
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #shared_out')?.textContent === 'shows-item-A'"
    ))
    close_tip()
    file.create(hold_file)
    withr::defer(unlink(hold_file))
    page$hover("#btn_b")
    # While the server works for item B (it waits for the test to delete the hold file), the box does not show item A's text.
    expect_true(page$wait_until(paste0(state_of, " === 'loading'")))
    expect_identical(
      page$evaluate("document.querySelector('.hc-tip:not([hidden]) .hc-output').dataset.stale"),
      "true"
    )
    expect_identical(
      page$evaluate("getComputedStyle(document.querySelector('.hc-tip:not([hidden]) .hc-output-host')).visibility"),
      "hidden"
    )
    unlink(hold_file)
    expect_true(page$wait_until(
      "document.querySelector('.hc-tip:not([hidden]) #shared_out')?.textContent === 'shows-item-B'"
    ))
    expect_identical(page$evaluate(state_of), "ready")
    close_tip()
  })

  it("leaves a pinned tip its output when another item's hint takes it, and gives it back", {
    page$click("#btn_a", wait = 0)
    expect_true(page$wait_until("document.querySelectorAll('.hc-tip-pin:not([hidden]) #shared_out').length === 1"))
    page$hover("#btn_b")
    expect_true(page$wait_until(
      "document.querySelectorAll('.hc-tip:not(.hc-tip-pin):not([hidden]) #shared_out').length === 1"
    ))
    # The pinned tip says where its output went instead of staying empty.
    expect_identical(
      page$evaluate("document.querySelector('.hc-tip-pin:not([hidden]) .hc-output').dataset.state"),
      "moved"
    )
    # The hint closes: the output goes back to the pin that is still open, not to the park.
    page$hover("#btn_solo")
    expect_true(page$wait_until("document.querySelectorAll('.hc-tip-pin:not([hidden]) #shared_out').length === 1"))
    expect_identical(
      page$evaluate("document.querySelector('.hc-tip-pin:not([hidden]) .hc-output').dataset.state"),
      "ready"
    )
    # The first Escape closes the hint of "btn_solo" and leaves the pin: the next test starts from that.
    page$press("Escape", wait = 0)
    expect_true(page$wait_closed())
  })

  it("goes back to an error with a clear message when the server does not answer Retry", {
    page$hover("#btn_quiet")
    expect_true(page$wait_until(paste0(state_of, " === 'error'")))
    page$evaluate("document.querySelector('.hc-tip:not([hidden]) .hc-output-retry').click()")
    expect_true(page$wait_until(paste0(state_of, " === 'loading'")))
    # Nothing re-runs the render, so the tip must not stay on "Loading…".
    expect_true(page$wait_until(paste0(state_of, " === 'error'")))
    expect_match(
      page$evaluate("document.querySelector('.hc-tip:not([hidden]) .hc-output-error-msg').textContent"),
      "did not run this output again",
      fixed = TRUE
    )
    expect_true(page$evaluate("!document.querySelector('.hc-tip:not([hidden]) .hc-output-retry').hidden"))
    # The first Escape closes the hint of "btn_quiet". The pin the test before left open (Item A's) stays, and a second
    # Escape closes it.
    page$press("Escape", wait = 0)
    expect_true(page$wait_closed())
    expect_true(page$wait_pinned())
    close_tip()
  })

  it("leaves the console without errors", {
    expect_identical(page$problems(), character())
  })
})

# A tip_output() in a tip_table() template: the output tag is in the page's UI, the table's own script parks it.
describe("tip_output() in a tip_table() template, in a live Shiny app", {
  skip_if_not_installed("DT")
  skip_if_not_installed("reactable")
  made <- start_app(function() {
    scores <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
    row_tip <- function(id) tip_template(tip_title("{{ team }}"), tip_output(id))
    ui <- shiny::fluidPage(
      DT::DTOutput("dt"),
      reactable::reactableOutput("rt"),
      shiny::textOutput("row_out"),
      shiny::textOutput("rt_row_out")
    )
    server <- function(input, output, session) {
      output$dt <- DT::renderDT(tip_table(DT::datatable(scores, rownames = FALSE), rows = row_tip("row_out")))
      output$rt <- reactable::renderReactable(tip_table(reactable::reactable(scores), rows = row_tip("rt_row_out")))
      output$row_out <- shiny::renderText("row-output-ready")
      output$rt_row_out <- shiny::renderText("rt-output-ready")
    }
    shiny::shinyApp(ui, server)
  })
  page <- local_page(made$url, environment())
  css <- engine_names()$css
  shown <- function(id, text) {
    sprintf("document.querySelector('.hc-tip:not([hidden]) #%s')?.textContent === '%s'", id, text)
  }

  it("parks the output at load and shows it in a DT row's tip", {
    expect_true(page$wait_until(with_attrs("document.querySelectorAll('#dt tbody tr[<attr:template>]').length === 2")))
    expect_true(page$wait_until("Boolean(document.querySelector('.hc-output-park #row_out'))"))
    page$hover("#dt tbody tr:first-child td:first-child")
    expect_true(page$wait_until(shown("row_out", "row-output-ready")))
    page$press("Escape", wait = 0)
    expect_true(page$wait_closed())
  })

  it("parks the output at load and shows it in a reactable row's tip", {
    expect_true(page$wait_until(with_attrs("document.querySelectorAll('#rt [<attr:template>]').length >= 2")))
    expect_true(page$wait_until("Boolean(document.querySelector('.hc-output-park #rt_row_out'))"))
    page$hover("#rt .rt-tbody .rt-tr:first-child .rt-td:first-child")
    expect_true(page$wait_until(shown("rt_row_out", "rt-output-ready")))
    page$press("Escape", wait = 0)
    expect_true(page$wait_closed())
  })

  it("leaves the console without errors", {
    expect_identical(page$problems(), character())
  })
})

# The ring of Retry follows the tip, as the rings of the tip's own buttons do (#505): the contrast preset's 3 px and its
# colour, and 2 px in the words' colour in a preset that sets neither.
describe("the focus ring of Retry in a tip", {
  app <- start_app(function() {
    item <- function(preset) {
      tip_on(
        htmltools::tags$div(preset, id = preset, tabindex = "0"),
        template = tip_template(tip_output(paste0("fails_", preset))),
        id = paste0(preset, "_tip"),
        pin = TRUE,
        style = preset
      )
    }
    ui <- bslib::page_fluid(
      use_hovercraft(),
      item("contrast"),
      item("sober"),
      shiny::textOutput("fails_contrast"),
      shiny::textOutput("fails_sober")
    )
    shiny::shinyApp(ui, function(input, output, session) {
      output$fails_contrast <- shiny::renderText(stop("no data"))
      output$fails_sober <- shiny::renderText(stop("no data"))
    })
  })
  page <- local_page(app$url, environment())

  it("is as wide as the preset says, in the preset's colour", {
    expect_true(page$wait_connected())
    rings <- lapply(c(contrast = "contrast", sober = "sober"), function(preset) {
      page$pin_key(paste0("#", preset))
      expect_true(page$wait_pinned())
      retry <- "document.querySelector('.hc-tip-pin:not([hidden]) .hc-output-retry')"
      expect_true(page$wait_until(sprintf("!!%s && %1$s.getClientRects().length > 0", retry)))
      # A key was the last input, so a focus set by the script shows its ring.
      got <- jsonlite::fromJSON(page$evaluate(sprintf(
        paste0(
          "(() => { const b = %s; b.focus(); const s = getComputedStyle(b);",
          " return JSON.stringify({ width: s.outlineWidth, ring: s.outlineColor, words: s.color }); })()"
        ),
        retry
      )))
      page$evaluate("window.Hovercraft.close(); 0")
      expect_true(page$wait_unpinned())
      got
    })
    expect_identical(rings$contrast$width, "3px")
    focus <- grDevices::col2rgb(preset_file("contrast")$light$focus)
    expect_identical(rings$contrast$ring, sprintf("rgb(%s)", paste(focus, collapse = ", ")))
    expect_identical(rings$sober$width, "2px")
    expect_identical(rings$sober$ring, rings$sober$words)
  })
})
