# What a page under test shows: a file, a Shiny app in a background R process, or a server of its own.

# Writes `...` (HTML tags) into a page file in a temporary folder, to open with `local_page()`. The file goes when the
# calling test ends. `dir` is the body's text direction ("rtl").
page_file <- function(..., dir = NULL, .env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".html", .local_envir = .env)
  htmltools::save_html(
    htmltools::tags$html(htmltools::tags$head(), htmltools::tags$body(style = "min-height: 700px;", dir = dir, ...)),
    file
  )
  file
}

# Puts `x` at a fixed spot of a page made with `page_file()`: `place(x, "left: 40px; top: 40px;")`.
place <- function(x, style) {
  htmltools::div(style = paste("position: absolute;", style), x)
}

# Starts the Shiny app `make(...)` gives and opens it: the page of `local_page()`, with the app's address, its process
# and its output as `page$app`. `page` holds more arguments for `local_page()`: `page = list(warnings = TRUE)`.
local_app <- function(make, ..., page = list(), env = parent.frame()) {
  app <- start_app(make, env = env, ...)
  c(do.call(local_page, c(list(app$url, env = env), page)), list(app = app))
}

# The teams most tables under test hold, the first `n` of six; `...` are more columns.
team_scores <- function(n = 3L, ...) {
  teams <- data.frame(team = c("Owls", "Foxes", "Hares", "Lynx", "Voles", "Moles"), wins = c(7, 5, 2, 9, 1, 4))
  data.frame(utils::head(teams, n), ...)
}

# A plain item that takes the focus and that a pointer can rest on.
focusable <- function(label, id, ..., width = "12rem") {
  htmltools::tags$div(label, id = id, tabindex = "0", class = "p-2 border", style = paste0("width: ", width), ...)
}

# For `output$seen` in an app: the inputs whose names match `pattern`, as the server sees them, as a JSON object with
# its names in order. `value` changes one before it is written. `page$reported()` and `page$wait_reported()` read it.
seen_inputs <- function(input, pattern, value = identity) {
  shiny::renderText({
    all <- shiny::reactiveValuesToList(input)
    seen <- lapply(all[sort(grep(pattern, names(all), value = TRUE))], value)
    jsonlite::toJSON(seen, auto_unbox = TRUE, null = "null")
  })
}

# A control that is off when the page is built.
turned_off <- function(control) htmltools::tagAppendAttributes(control, disabled = "disabled")

# `data` as a DT output with row tips, drawn in the browser (`server = FALSE`), so the page has every row.
tipped_dt <- function(data, rows, id, ..., options = list(dom = "t")) {
  DT::renderDT(
    tip_table(DT::datatable(data, rownames = FALSE, options = options), rows = rows, id = id, ...),
    server = FALSE
  )
}

# The functions above an app under test may call: it runs in a background R process, where these files are not loaded.
app_kit <- c("team_scores", "focusable", "seen_inputs", "turned_off", "tipped_dt")

# The selectors of an item by its tip's `id`, of the `n`-th data row of a tipped table (DT or reactable) in the output
# `id`, and of the wrapper `when_disabled` puts round the control with this id.
item_css <- function(id) sprintf("[<attr:id>=\"%s\"]", id)
row_css <- function(id, n) sprintf("#%1$s :is(tbody tr, [role=row])[<attr:id>=\"%1$s/row/%2$d\"]", id, as.integer(n))
wrapper_css <- function(id) sprintf(".%s:has(#%s)", disabled_class(), id)

# Polls `check()` every `poll` seconds until it is true on `holds` polls in a row, and says so; false when `seconds`
# pass first. For what only R can see (a process, a file, the console's warnings): what a page shows is for
# `page$wait_until()`. The answer is what the polls saw, never a fresh look after the loop: a check that is true for one
# poll and changes before a last look would otherwise fail a test at once ("waited 0.1 s of 30 s", #128).
wait_polls <- function(check, seconds, poll = 0.05, holds = 2L) {
  deadline <- Sys.time() + seconds
  run <- 0L
  repeat {
    run <- if (isTRUE(check())) run + 1L else 0L
    if (run >= holds) {
      return(TRUE)
    }
    if (Sys.time() >= deadline) {
      return(FALSE)
    }
    Sys.sleep(poll)
  }
}

# Starts `run(...)` in a background R process with hovercraft loaded, and waits until the server it starts answers:
# `run` prints "Serving on http://127.0.0.1:<port>" once it is up. The process stops when `env` ends, pass or fail, so a
# test that fails early leaves no R behind. Gives its address (`url`), the process (`proc`) and its output (`report()`).
# The address is the one this process prints, so the server that answers there is this one, never another test's.
start_server <- function(run, args = list(), env = parent.frame()) {
  environment(run) <- globalenv()
  proc <- callr::r_bg(
    function(run, args, kit, path) {
      if (dir.exists(file.path(path, "inst"))) {
        pkgload::load_all(path, quiet = TRUE)
      } else {
        library(hovercraft)
      }
      list2env(kit, globalenv())
      do.call(run, args)
    },
    args = list(
      run = run,
      args = args,
      kit = lapply(mget(app_kit, inherits = TRUE), `environment<-`, globalenv()),
      path = find.package("hovercraft")
    ),
    supervise = TRUE
  )
  withr::defer(proc$kill(), envir = env)
  output <- app_output(proc)
  url <- wait_listening(proc, output)
  if (is.null(url) || !wait_for_app(proc, url)) {
    # Say why: a page that never connects tells nothing about an app that did not start (#175).
    cli::cli_abort(c("The test app did not start{if (!is.null(url)) paste0(' answering at ', url)}.", output$report()))
  }
  list(url = url, proc = proc, report = output$report)
}

# Starts the Shiny app `make(...)` gives. It picks its own port and tries another when the one it picked was taken in the
# meantime (a port that is free when picked can be taken before the app binds it: test files run in parallel). Shiny
# prints "Listening on" before it tries the port, so the app says "Serving on" itself, from a callback that runs only
# once Shiny serves requests. `ports` is for the helpers' own tests: ports to try first.
start_app <- function(make, env = parent.frame(), ..., ports = integer()) {
  environment(make) <- globalenv()
  start_server(
    function(make, args, ports) {
      app <- do.call(make, args)
      for (attempt in 1:5) {
        # The range of browser_port(), written out: this runs in the app's own R, where the helpers are not loaded.
        port <- if (attempt <= length(ports)) ports[[attempt]] else httpuv::randomPort(min = 20000L, max = 49151L)
        serving <- later::later(function() message("Serving on http://127.0.0.1:", port), 0)
        taken <- tryCatch(
          {
            shiny::runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE)
            FALSE
          },
          error = function(e) {
            serving() # the port was taken: this attempt never served, so it says nothing
            if (grepl("Failed to create server", conditionMessage(e))) TRUE else stop(e)
          }
        )
        if (!taken) {
          return(invisible())
        }
        message("Port ", port, " was taken; trying another.")
      }
      stop("The app found no free port in 5 tries.")
    },
    args = list(make = make, args = list(...), ports = ports),
    env = env
  )
}

# The address a server in `proc` prints once it serves (see `start_server()`), or NULL when the process ends or the
# shared limit passes first. Shiny's own "Listening on" comes before a taken port fails.
wait_listening <- function(proc, output) {
  heard <- character()
  wait_polls(
    function() {
      heard <<- utils::tail(grep("^Serving on http://127\\.0\\.0\\.1:[0-9]+", output$read(), value = TRUE), 1L)
      length(heard) == 1L || !proc$is_alive()
    },
    browser_wait(),
    holds = 1L
  )
  if (length(heard) == 1L) sub("^Serving on ", "", heard)
}

# Whether the server in `proc` answers at `url`, waiting for at most the shared limit: false when it stopped.
wait_for_app <- function(proc, url) {
  up <- FALSE
  wait_polls(
    function() {
      up <<- !is.null(tryCatch(suppressWarnings(readLines(url, n = 1L)), error = function(e) NULL))
      up || !proc$is_alive()
    },
    browser_wait(),
    holds = 1L
  )
  up
}

# What a background process has printed so far, kept: reading a callr process's output empties it, and an app's error
# output is needed both to find its address and to say why it stopped. `lines()` gives everything read, `read()` reads
# what is new first, `report()` is a few lines for a failure message.
app_output <- function(proc) {
  err <- character()
  out <- character()
  read <- function() {
    err <<- c(err, proc$read_error_lines())
    out <<- c(out, proc$read_output_lines())
    invisible(err)
  }
  tail_of <- function(lines) if (length(lines) == 0L) "(nothing)" else paste(utils::tail(lines, 20L), collapse = "\n")
  report <- function() {
    read()
    c(
      "i" = if (proc$is_alive()) "Its process is still running." else "Its process has ended.",
      "i" = paste0("Its error output (the last lines):\n", tail_of(err)),
      "i" = paste0("Its output (the last lines):\n", tail_of(out))
    )
  }
  list(read = read, lines = function() err, report = report)
}

# A free port for a server a test page loads. Chrome refuses some ports below 10081 for any page (1720, 5060, 6000 and
# others: net::ERR_UNSAFE_PORT), and httpuv::randomPort() can pick one (a macOS run picked 1720), so the port comes
# from above them.
browser_port <- function() httpuv::randomPort(min = 20000L, max = 49151L)
