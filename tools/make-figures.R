# Makes the pictures in vignettes/articles/figures/ with headless Chrome. Run by hand from the package root:
#
#   Rscript tools/make-figures.R
#
# An article must build with no Chrome, so its pictures are made here and kept in the repository. Run this again
# when a tip's look changes. Needs chromote, bslib, pkgload and a Chrome; the Shiny pictures also need callr and shiny.
# Name parts to make only those, such as `Rscript tools/make-figures.R shiny`: default, theme, bs-theme, template,
# shiny, recipes; or recipe ids, such as `Rscript tools/make-figures.R disabled form`, for those recipes only. The
# recipes part runs each app in vignettes/articles/recipes/apps/ as it is shown on the website and
# saves its picture in vignettes/articles/recipes/figures/; the website's Recipes gallery uses the same pictures.

stopifnot(
  file.exists("DESCRIPTION"),
  requireNamespace("chromote", quietly = TRUE),
  requireNamespace("bslib", quietly = TRUE)
)
pkgload::load_all(quiet = TRUE)
out <- file.path("vignettes", "articles", "figures")
only <- commandArgs(TRUE)
want <- function(part) length(only) == 0L || part %in% only
dir.create(out, showWarnings = FALSE, recursive = TRUE)

browser <- chromote::Chrome$new(
  args = c(chromote::default_chrome_args(), paste0("--user-data-dir=", tempfile("hovercraft-chrome-")))
)
on.exit(browser$close(), add = TRUE)
chrome <- chromote::Chromote$new(browser = browser)
on.exit(chrome$close(), add = TRUE)

# One picture: the page, the page's own mode, the tag to rest on, and the file it is saved to.
shoot <- function(page, name, mode = "light", on = "#go", width = 420, height = 150) {
  dir <- tempfile("page-")
  dir.create(dir)
  path <- file.path(dir, "page.html")
  htmltools::save_html(page, path)
  session <- chromote::ChromoteSession$new(parent = chrome, width = width, height = height)
  on.exit(session$close(), add = TRUE)
  session$Page$navigate(paste0("file://", path))
  evaluate <- function(js) session$Runtime$evaluate(js, returnByValue = TRUE)$result$value
  deadline <- Sys.time() + 10
  while (!isTRUE(evaluate(sprintf("typeof %s === 'object'", engine_names()$global))) && Sys.time() < deadline) {
    Sys.sleep(0.1)
  }
  evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s')", mode))
  box <- jsonlite::fromJSON(evaluate(sprintf(
    "(() => { const r = document.querySelector('%s').getBoundingClientRect(); return JSON.stringify([r.x + 10, r.y + r.height / 2]); })()",
    on
  )))
  session$Input$dispatchMouseEvent(type = "mouseMoved", x = width - 2, y = height - 2)
  Sys.sleep(0.2)
  session$Input$dispatchMouseEvent(type = "mouseMoved", x = box[[1]] - 2, y = box[[2]])
  session$Input$dispatchMouseEvent(type = "mouseMoved", x = box[[1]], y = box[[2]])
  Sys.sleep(0.7)
  shot <- session$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(shot$data), file.path(out, paste0(name, ".png")))
  message("wrote ", file.path(out, paste0(name, ".png")))
}

button <- function(text = "Runs the **check**") {
  tip_on(htmltools::tags$button(id = "go", class = "btn btn-primary", "Run"), text)
}
page <- function(..., style = NULL) {
  bslib::page_fluid(use_hovercraft(style = style), htmltools::tags$div(style = "padding: 16px", ...))
}

# 1. The page's own bslib variables, and the page turning dark.
if (want("default")) {
  for (mode in c("light", "dark")) {
    shoot(page(button()), paste0("default-", mode), mode)
  }
}

# 2. A theme of the developer's own roles.
brand <- tip_theme(
  light = list(bg = "#1b3a6b", text = "#ffffff", radius = 10, shadow = "0 6px 18px rgba(27, 58, 107, 0.35)"),
  dark = list(bg = "#9ec5fe", text = "#0b1f3a")
)
if (want("theme")) {
  for (mode in c("light", "dark")) {
    shoot(page(button(), style = brand), paste0("theme-", mode), mode)
  }
}

# 3. A bslib theme, read through its variables.
warm <- bslib::bs_theme(
  version = 5,
  bg = "#fdf6e3",
  fg = "#073642",
  primary = "#268bd2",
  "border-radius" = "0.6rem",
  "body-bg-dark" = "#002b36",
  "body-color-dark" = "#eee8d5"
)
if (want("bs-theme")) {
  for (mode in c("light", "dark")) {
    shoot(page(button(), style = warm), paste0("bs-theme-", mode), mode)
  }
}

# 4. A template, filled from a record.
invisible(tip_define(
  diff = tip_template(
    tip_title("{{ label }}"),
    tip_badge("{{ status }}", status = "warning"),
    tip_fields(Records = "{{ records | number:0 }}", Differences = "{{ differences | number:0 }}"),
    tip_text("{{ share | percent:1 }} of the records differ.")
  )
))
row <- list(label = "ADAE", status = "Check", records = 5304, differences = 3, share = 0.0006)
templated <- tip_on(
  htmltools::tags$button(id = "go", class = "btn btn-outline-secondary", "ADAE"),
  template = "diff",
  record = row
)
templates <- tip_define(
  diff = tip_template(
    tip_title("{{ label }}"),
    tip_badge("{{ status }}", status = "warning"),
    tip_fields(Records = "{{ records | number:0 }}", Differences = "{{ differences | number:0 }}"),
    tip_text("{{ share | percent:1 }} of the records differ.")
  )
)
for (mode in if (want("template")) c("light", "dark")) {
  shoot(
    bslib::page_fluid(templates, htmltools::tags$div(style = "padding: 16px", templated)),
    paste0("template-", mode),
    mode,
    height = 200
  )
}

# 5. The Shiny article: a pinned tip with the input the server got, and a pinned tip rewritten by tip_update(). Each app
# runs in its own R process; the reader's steps are sent to the page, and the picture is taken once the server's text
# says the round trip is done. `app` is a function that returns the app, or the path of an app file; the path of an R
# Markdown file (.Rmd) is knitted in its own R process and its page opened as a file, with no Shiny. With `crop`, the
# picture is cut to the drawn content in that shape (width / height), at twice the pixels.
shoot_app <- function(app, name, steps, done, width = 640, height = 140, dir = out, crop = NULL) {
  knitted <- is.character(app) && grepl("\\.Rmd$", app)
  if (knitted) {
    url <- paste0(
      "file://",
      callr::r(
        function(app, to) {
          pkgload::load_all(quiet = TRUE)
          rmarkdown::render(app, output_dir = to, intermediates_dir = to, envir = new.env(), quiet = TRUE)
        },
        args = list(app = app, to = tempfile("knitted-"))
      )
    )
  } else {
    port <- httpuv::randomPort()
    url <- sprintf("http://127.0.0.1:%d", port)
    proc <- callr::r_bg(
      function(app, port) {
        pkgload::load_all(quiet = TRUE)
        shiny::runApp(if (is.character(app)) shiny::shinyAppFile(app) else app(), port = port, launch.browser = FALSE)
      },
      args = list(app = app, port = port)
    )
    on.exit(proc$kill(), add = TRUE)
  }
  session <- chromote::ChromoteSession$new(parent = chrome, width = width, height = height)
  on.exit(session$close(), add = TRUE)
  evaluate <- function(js) session$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE)$result$value
  wait_for <- function(js) {
    deadline <- Sys.time() + 20
    while (!isTRUE(evaluate(js)) && Sys.time() < deadline) {
      Sys.sleep(0.1)
    }
    if (!isTRUE(evaluate(js))) {
      stop(name, ": waited in vain for ", js, "; page says: ", evaluate("document.body.innerText"))
    }
  }
  deadline <- Sys.time() + 30
  repeat {
    went <- tryCatch(session$Page$navigate(url, wait_ = TRUE), error = function(e) {
      NULL
    })
    if (!is.null(went) && !nzchar(went$errorText %||% "")) {
      break
    }
    if (Sys.time() > deadline) {
      stop(name, ": the app did not start")
    }
    Sys.sleep(0.3)
  }
  wait_for(
    if (knitted) {
      sprintf("typeof %s === 'object'", engine_names()$global)
    } else {
      "document.documentElement.classList.contains('shiny-busy') === false && !!window.Shiny?.shinyapp?.isConnected()"
    }
  )
  steps(session, evaluate, wait_for)
  wait_for(done)
  Sys.sleep(0.5)
  clip <- NULL
  if (!is.null(crop)) {
    # The right and bottom edges of what is drawn: its words, controls and pictures (an empty block spans the page).
    # Words that reach past the window, such as a region kept for screen readers, do not count: no picture shows them
    edge <- jsonlite::fromJSON(evaluate(
      "(() => { let r = 0, b = 0;
        const add = (x) => {
          if (x.width && x.height && x.right <= innerWidth + 1 && x.bottom <= innerHeight + 1) {
            r = Math.max(r, x.right); b = Math.max(b, x.bottom);
          }
        };
        const walk = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
        while (walk.nextNode()) {
          const t = walk.currentNode;
          if (!t.textContent.trim() || !t.parentElement.checkVisibility()) continue;
          const range = document.createRange();
          range.selectNodeContents(t);
          add(range.getBoundingClientRect());
        }
        for (const e of document.querySelectorAll('img, input, select, button, textarea, canvas, svg')) {
          if (e.checkVisibility()) add(e.getBoundingClientRect());
        }
        return JSON.stringify([r, b]); })()"
    ))
    clip_width <- min(width, max(edge[[1]] + 24, (edge[[2]] + 24) * crop))
    clip <- list(x = 0, y = 0, width = clip_width, height = min(height, clip_width / crop), scale = 2)
  }
  shot <- if (is.null(clip)) {
    session$Page$captureScreenshot(format = "png")
  } else {
    session$Page$captureScreenshot(format = "png", clip = clip)
  }
  writeBin(jsonlite::base64_dec(shot$data), file.path(dir, paste0(name, ".png")))
  message("wrote ", file.path(dir, paste0(name, ".png")))
}

# Rests the pointer on `selector`, as a reader does to see a tip's hint.
rest_on <- function(session, evaluate, selector) {
  at <- jsonlite::fromJSON(evaluate(sprintf(
    "(() => { const r = document.querySelector('%s').getBoundingClientRect();
      return JSON.stringify([r.x + 10, r.y + r.height / 2]); })()",
    selector
  )))
  session$Input$dispatchMouseEvent(type = "mouseMoved", x = 2, y = 2)
  session$Input$dispatchMouseEvent(type = "mouseMoved", x = at[[1]] - 2, y = at[[2]])
  session$Input$dispatchMouseEvent(type = "mouseMoved", x = at[[1]], y = at[[2]])
  Sys.sleep(0.7)
}

# Rests the pointer on `selector` and presses P, as a reader pins a tip.
pin_by_key <- function(session, evaluate, selector) {
  rest_on(session, evaluate, selector)
  session$Input$dispatchKeyEvent(type = "keyDown", key = "p", code = "KeyP", text = "p")
  session$Input$dispatchKeyEvent(type = "keyUp", key = "p", code = "KeyP")
}

# Clicks the middle of `selector`, as a reader does to pin a tip with pin = "click".
click_on <- function(session, evaluate, selector) {
  at <- jsonlite::fromJSON(evaluate(sprintf(
    "(() => { const r = document.querySelector('%s').getBoundingClientRect();
      return JSON.stringify([r.x + r.width / 2, r.y + r.height / 2]); })()",
    selector
  )))
  for (type in c("mousePressed", "mouseReleased")) {
    session$Input$dispatchMouseEvent(type = type, x = at[[1]], y = at[[2]], button = "left", clickCount = 1)
  }
}

if (want("shiny")) {
  shoot_app(
    function() {
      shiny::shinyApp(
        shiny::fluidPage(
          tip_on(
            shiny::actionButton("run", "Run"),
            "Runs the **check** on every dataset",
            pin = TRUE,
            events = "pin",
            id = "run"
          ),
          htmltools::tags$div(style = "margin-top: 70px", shiny::textOutput("state"))
        ),
        function(input, output, session) {
          output$state <- shiny::renderText({
            if (is.null(input$run_pin)) "Nothing pinned yet" else paste("The tip is", input$run_pin$state)
          })
        }
      )
    },
    "shiny-pin",
    function(session, evaluate, wait_for) pin_by_key(session, evaluate, "#run"),
    "document.getElementById('state').textContent === 'The tip is pinned'"
  )
  shoot_app(
    function() {
      shiny::shinyApp(
        shiny::fluidPage(
          tip_on(shiny::actionButton("run", "Run"), "Runs the **check**", id = "run", pin = TRUE, events = "pin"),
          shiny::actionButton("help", "Show me"),
          htmltools::tags$div(style = "margin-top: 70px", shiny::textOutput("heard"))
        ),
        function(input, output, session) {
          shiny::observeEvent(input$help, tip_show("run"))
          shiny::observeEvent(input$run_pin, {
            if (identical(input$run_pin$state, "pinned")) {
              tip_update("run", text = "Runs the **check**. Last run: **12 minutes** ago")
            }
          })
          output$heard <- shiny::renderText({
            shiny::req(input$run_pin)
            paste("The server heard:", input$run_pin$state)
          })
        }
      )
    },
    "shiny-update",
    function(session, evaluate, wait_for) pin_by_key(session, evaluate, "#run"),
    "document.getElementById('heard').textContent === 'The server heard: updated'"
  )
}

# 6. The website's recipes: each app file as the recipe shows it, one picture each. A recipe's steps are what a reader
# does; `done` is what the page shows once the tip is drawn.
recipes <- list(
  form = list(
    steps = function(session, evaluate, wait_for) {
      pin_by_key(session, evaluate, "#open")
      wait_for("!!document.querySelector('#save')?.offsetParent")
      evaluate("document.getElementById('save').click()")
    },
    done = "document.getElementById('result').textContent === 'Saved: Approve'"
  ),
  disabled = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#run"),
    done = "document.body.innerText.includes('pick a dataset first')"
  ),
  `live-chart` = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#north"),
    done = "!!document.querySelector('#trend_plot img')?.complete &&
      !!document.querySelector('#trend_plot img')?.offsetParent"
  ),
  `from-server` = list(
    steps = function(session, evaluate, wait_for) {
      evaluate("document.getElementById('upload').click()")
    },
    done = "document.body.innerText.includes('Your file is in')"
  ),
  `approve-row` = list(
    steps = function(session, evaluate, wait_for) {
      wait_for("!!document.querySelector('#queue tbody tr')")
      pin_by_key(session, evaluate, "#queue tbody tr:nth-child(3)")
      wait_for("!!document.querySelector('#decide')?.offsetParent")
      evaluate("document.getElementById('decide').click()")
      # The line above the table pushes the rows down; take the pointer off them, so no other row's hint borrows the form
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 700, y = 390)
    },
    done = "document.getElementById('decided').textContent === 'R-103: approved' &&
      !!document.querySelector('#decide')?.offsetParent"
  ),
  # All three tips pinned, so that the three looks show at once
  `edit-preset` = list(
    steps = function(session, evaluate, wait_for) {
      for (id in c("#themed", "#edited", "#green")) {
        pin_by_key(session, evaluate, id)
      }
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 700, y = 390)
    },
    # Each tip, found beside its own button, has its look: the theme's serif, the preset's fill with a rounder corner
    # and monospace, and the team's fill. A style that did not apply saves no picture
    done = "(() => {
      const pins = [...document.querySelectorAll('.hc-tip-pin:not([hidden])')];
      if (pins.length !== 3 || document.querySelector('[data-hc-open=hint]')) return false;
      const beside = (id) => {
        const b = document.querySelector(id).getBoundingClientRect(), y = b.y + b.height / 2;
        const pin = pins.find((p) => p.getBoundingClientRect().top < y && p.getBoundingClientRect().bottom > y);
        return pin && pin.innerText.includes('Built from 12 files') ? getComputedStyle(pin) : null;
      };
      const themed = beside('#themed'), edited = beside('#edited'), green = beside('#green');
      if (!themed || !edited || !green) return false;
      const dark = document.documentElement.getAttribute('data-bs-theme') === 'dark';
      const sober = dark ? 'rgb(24, 28, 33)' : 'rgb(251, 250, 246)';
      const team = dark ? 'rgb(5, 46, 22)' : 'rgb(220, 252, 231)';
      return themed.fontFamily.includes('Georgia') && ![sober, team].includes(themed.backgroundColor) &&
        edited.fontFamily.includes('monospace') && edited.borderTopLeftRadius === '14px' &&
        edited.backgroundColor === sober && green.backgroundColor === team;
    })()"
  ),
  `tip-parts` = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#job"),
    done = "document.body.innerText.includes('SELECT * FROM visits')"
  ),
  # The box's tip opens below it and covers none of the marked words
  marker = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, ".card"),
    done = "document.body.innerText.includes('older than a week')"
  ),
  join = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#tuned"),
    done = "document.body.innerText.includes('The same curve')"
  ),
  # The pointer goes from one button to the next without leaving the toolbar, so the tip glides to the second
  `toolbar-glide` = list(
    steps = function(session, evaluate, wait_for) {
      rest_on(session, evaluate, "#sort")
      wait_for("document.body.innerText.includes('Sort by visit date')")
      at <- jsonlite::fromJSON(evaluate(
        "(() => { const r = document.querySelector('#columns').getBoundingClientRect();
          return JSON.stringify([r.x + r.width / 2, r.y + r.height / 2]); })()"
      ))
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = at[[1]], y = at[[2]])
    },
    # The tip says the second button's words, has stopped moving and lies under that button
    done = "(() => {
      const tip = document.querySelector('.hc-tip:not(.hc-tip-pin):not([hidden])');
      if (!tip || !tip.innerText.includes('Choose columns') || document.getAnimations().length) return false;
      const t = tip.getBoundingClientRect(), b = document.querySelector('#columns').getBoundingClientRect();
      return Math.abs(t.left - b.left) < 4 && t.top >= b.bottom;
    })()"
  ),
  # A pulse stops once its tip has shown, so the pointer stays away from the buttons. A reader who asks for less
  # motion sees the pulse held still, which makes the same picture every time.
  `new-feature` = list(
    steps = function(session, evaluate, wait_for) {
      session$Emulation$setEmulatedMedia(features = list(list(name = "prefers-reduced-motion", value = "reduce")))
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 700, y = 390)
      wait_for("!!document.querySelector('#compare')")
      Sys.sleep(0.5)
    },
    done = "document.querySelector('#compare[data-hc-pulse-shape=ring]:not([data-hc-pulse-seen])') !== null &&
      !document.querySelector('[data-hc-open]')"
  ),
  `template-record` = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#clinic_3"),
    done = "document.body.innerText.includes('252 of 2310')"
  ),
  `status-card` = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#site_2"),
    done = "document.body.innerText.includes('Behind plan')"
  ),
  # The tip is pinned so that its Copy button shows
  `copy-code` = list(
    steps = function(session, evaluate, wait_for) {
      pin_by_key(session, evaluate, "#rerun")
      wait_for("!![...document.querySelectorAll('button')].find(b => b.textContent.trim() === 'Copy')?.offsetParent")
      evaluate("[...document.querySelectorAll('button')].find(b => b.textContent.trim() === 'Copy').click()")
    },
    done = "document.getElementById('copied').textContent === 'Copied the code'"
  ),
  # More opens the long form and pins the tip, so it stays when the pointer leaves
  `long-definition` = list(
    steps = function(session, evaluate, wait_for) {
      rest_on(session, evaluate, "[data-hc-id=screen_failure]")
      wait_for("!![...document.querySelectorAll('button')].find(b => b.textContent.trim() === 'More')?.offsetParent")
      evaluate("[...document.querySelectorAll('button')].find(b => b.textContent.trim() === 'More').click()")
      wait_for("!!document.querySelector('.hc-tip-pin:not([hidden])')")
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 700, y = 390)
    },
    done = "(() => {
      const tip = document.querySelector('.hc-tip-pin:not([hidden])');
      return !!tip && tip.innerText.includes('section 5.2') &&
        [...document.querySelectorAll('button')].some((b) => b.textContent.trim() === 'Less' && b.offsetParent) &&
        !document.querySelector('[data-hc-open=hint]');
    })()"
  ),
  # A knitted R Markdown page, with no Shiny: the tip of a button filled from its row
  `static-page` = list(
    steps = function(session, evaluate, wait_for) rest_on(session, evaluate, "#north"),
    done = "document.body.innerText.includes('North clinic')"
  ),
  `which-pinned` = list(
    steps = function(session, evaluate, wait_for) {
      pin_by_key(session, evaluate, "#north")
      pin_by_key(session, evaluate, "#east")
    },
    done = "document.getElementById('now').textContent === 'Pinned now: North, East' &&
      document.getElementById('last').textContent.includes('East pinned')"
  ),
  # The tip shows the error and its Retry button
  retry = list(
    steps = function(session, evaluate, wait_for) pin_by_key(session, evaluate, "#report"),
    done = "!!document.querySelector('.hc-tip-pin:not([hidden]) .hc-output-retry')?.offsetParent"
  ),
  module = list(
    steps = function(session, evaluate, wait_for) pin_by_key(session, evaluate, "#north-run"),
    done = "document.getElementById('north-state').textContent === 'North: pinned' &&
      document.body.innerText.includes('12 minutes')"
  ),
  # A cell's own tip, with the corner marks on the cells and headers that have one
  `columns-headers` = list(
    steps = function(session, evaluate, wait_for) {
      wait_for("!!document.querySelector('tbody tr')")
      rest_on(session, evaluate, "tbody tr:nth-child(2) td:nth-child(3)")
    },
    # The tip is open, and the corner marks are drawn: 4 site cells, 4 dropped cells and 2 headers
    done = "document.body.innerText.includes('of 62 left') &&
      document.querySelectorAll('[data-hc-marker=corner]').length === 10"
  ),
  `row-from-server` = list(
    steps = function(session, evaluate, wait_for) {
      wait_for("!!document.querySelector('#clinics tbody tr')")
      evaluate("document.getElementById('longest').click()")
    },
    done = "document.body.innerText.includes('21 days to the next free slot')"
  ),
  # Pin the third row first: a pinned row's card is a row of the table, so the second row's place does not move
  `compare-rows` = list(
    steps = function(session, evaluate, wait_for) {
      wait_for("!!document.querySelector('tbody tr')")
      pin_by_key(session, evaluate, "tbody tr:nth-child(3)")
      pin_by_key(session, evaluate, "tbody tr:nth-child(2)")
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 2, y = 2)
    },
    # Two cards open with what the table hides, and no hint left on the page
    done = "document.querySelectorAll('.hc-panel-box > .hc-tip').length === 2 &&
      ['Failing', 'Recovered', 'Mail server refused', 'Disk full at 23:40'].every(
        (words) => [...document.querySelectorAll('.hc-panel-box')].some((box) => box.innerText.includes(words))
      ) &&
      !document.querySelector('[data-hc-open=hint]')"
  ),
  # The second row is pinned, and the chart beside the table is its own
  `pin-row-chart` = list(
    steps = function(session, evaluate, wait_for) {
      wait_for("!!document.querySelector('#table tbody tr')")
      pin_by_key(session, evaluate, "#table tbody tr:nth-child(2)")
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 2, y = 400)
    },
    done = "document.getElementById('chart_title').textContent === 'South: visits a week' &&
      !!document.querySelector('#chart img')?.complete && document.querySelector('#chart img').naturalWidth > 0 &&
      !document.getElementById('chart').classList.contains('recalculating') &&
      document.querySelectorAll('.hc-panel-box > .hc-tip').length === 1 &&
      ['Change on last week', '19 visits'].every(
        (words) => document.querySelector('.hc-panel-box').innerText.includes(words)
      ) &&
      !document.querySelector('[data-hc-open=hint]')"
  ),
  # A click pins the figure's tip, so that the formula, the source and the code with its Copy button all show
  `number-source` = list(
    steps = function(session, evaluate, wait_for) {
      click_on(session, evaluate, "[data-hc-id=missed]")
      wait_for("!!document.querySelector('.hc-tip-pin:not([hidden])')")
      session$Input$dispatchMouseEvent(type = "mouseMoved", x = 700, y = 390)
    },
    done = "['201 missed ÷ 1840 booked = 10.9%', 'visits, 1 to 30 November', 'sum(visits[[\"missed\"]])'].every(
        (words) => !!document.querySelector('.hc-tip-pin:not([hidden])')?.innerText.includes(words)
      ) &&
      !![...document.querySelectorAll('.hc-tip-pin:not([hidden]) button')].find((b) => b.textContent.trim() === 'Copy')
        ?.offsetParent &&
      !document.querySelector('[data-hc-open=hint]')"
  )
)
chosen <- intersect(only, names(recipes))
unknown <- setdiff(only, c("default", "theme", "bs-theme", "template", "shiny", "recipes", names(recipes)))
if (length(unknown) > 0L) {
  warning("Not a part or a recipe, so nothing is made for it: ", paste(unknown, collapse = ", "), call. = FALSE)
}
if (want("recipes") || length(chosen) > 0L) {
  recipe_dir <- file.path("vignettes", "articles", "recipes")
  for (id in if (length(chosen) > 0L) chosen else names(recipes)) {
    for (mode in c("light", "dark")) {
      r <- recipes[[id]]
      # The app's page takes the mode first, as a page under bslib's dark mode does; the site shows the matching one
      steps <- function(session, evaluate, wait_for) {
        evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s')", mode))
        r$steps(session, evaluate, wait_for)
      }
      shoot_app(
        # A recipe for a page with no Shiny has a document to knit, apps/_<id>.Rmd, in place of apps/<id>.R
        normalizePath(Find(file.exists, file.path(recipe_dir, "apps", c(paste0("_", id, ".Rmd"), paste0(id, ".R"))))),
        if (mode == "dark") paste0(id, "-dark") else id,
        steps,
        r$done,
        # 16:9, the shape of a gallery card's picture
        width = 720,
        height = 405,
        crop = 16 / 9,
        dir = file.path(recipe_dir, "figures")
      )
    }
  }
}
