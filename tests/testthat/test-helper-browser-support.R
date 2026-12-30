# The browser test helper's own rules (`helper-browser.R`), tested without starting a Chrome.
describe("the shared Chrome's restart limit", {
  it("counts a replacement and warns, until the run has used its replacements up", {
    withr::defer(test_browser_env$restarts <- 0L)
    test_browser_env$restarts <- 0L
    for (i in seq_len(chrome_restart_limit)) {
      expect_no_error(suppressMessages(chrome_count_restart("its process has ended")))
    }
    expect_identical(test_browser_env$restarts, chrome_restart_limit)
    skipped <- tryCatch(chrome_count_restart("its process has ended"), skip = function(cond) cond)
    expect_s3_class(skipped, "skip")
    expect_match(conditionMessage(skipped), "remaining browser tests are skipped")
    expect_identical(test_browser_env$restarts, chrome_restart_limit)
  })
})

describe("wait_for_app()", {
  it("answers true once the address answers", {
    page <- withr::local_tempfile(fileext = ".html")
    writeLines("<p>up</p>", page)
    app <- list(is_alive = function() TRUE)
    expect_true(wait_for_app(app, paste0("file://", page)))
  })

  it("answers false at once when the app has stopped", {
    app <- list(is_alive = function() FALSE)
    expect_false(wait_for_app(app, paste0("file://", withr::local_tempfile())))
  })
})

# The wait that every browser test uses (#128): it answers from what its polls saw.
describe("wait_polls()", {
  # A check that answers from a script, then repeats its last answer; `calls()` says how often it was asked.
  scripted <- function(answers) {
    n <- 0L
    list(
      check = function() {
        n <<- n + 1L
        answers[[min(n, length(answers))]]
      },
      calls = function() n
    )
  }

  it("answers true for a condition that holds, after two polls", {
    page <- scripted(list(TRUE))
    expect_true(wait_polls(page$check, seconds = 5, poll = 0.01))
    expect_identical(page$calls(), 2L)
  })

  it("does not answer on a poll that was true once and then changed: it waits for two in a row", {
    # True, false, then true for good: one true poll is not enough. The old wait left its loop on the first true poll,
    # looked once more, saw false and answered false at once.
    page <- scripted(list(TRUE, FALSE, TRUE, TRUE))
    expect_true(wait_polls(page$check, seconds = 5, poll = 0.01))
    expect_identical(page$calls(), 4L)
  })

  it("answers false at the limit for a condition that is true for one poll and never again", {
    page <- scripted(list(TRUE, FALSE))
    started <- Sys.time()
    expect_false(wait_polls(page$check, seconds = 0.3, poll = 0.01))
    expect_gte(as.numeric(Sys.time() - started, units = "secs"), 0.25)
  })

  it("answers false at the limit for a condition that never holds, and treats an error value as false", {
    expect_false(wait_polls(function() NULL, seconds = 0.1, poll = 0.01))
    expect_false(wait_polls(function() NA, seconds = 0.1, poll = 0.01))
  })

  it("does not look again after the limit: what the last polls saw is the answer", {
    page <- scripted(list(FALSE, FALSE, TRUE))
    # The limit passes on the third poll, which is true once: not enough, and no extra look turns it into an answer.
    expect_false(wait_polls(page$check, seconds = 0.02, poll = 0.015))
    expect_lte(page$calls(), 4L)
  })
})

describe("skip_if_no_browser()", {
  it("skips a file that needs a package which is not installed, and names it", {
    withr::local_envvar(NOT_CRAN = "true")
    skip_if_not_installed("chromote")
    skip_if(is.null(chromote::find_chrome()), "No Chrome on this machine")
    skipped <- tryCatch(skip_if_no_browser("notapackage.hovercraft"), skip = function(cond) cond)
    expect_s3_class(skipped, "skip")
    expect_match(conditionMessage(skipped), "notapackage.hovercraft", fixed = TRUE)
  })

  it("skips on CRAN", {
    withr::local_envvar(NOT_CRAN = "false")
    expect_s3_class(tryCatch(skip_if_no_browser(), skip = function(cond) cond), "skip")
  })
})

describe("browser_port()", {
  it("gives a port above the ones Chrome refuses, as start_app() does in the app's own R", {
    skip_if_not_installed("httpuv")
    expect_true(all(replicate(100L, browser_port()) > 10080L))
    expect_match(paste(deparse(start_app), collapse = " "), "randomPort(min = 20000L, max = 49151L)", fixed = TRUE)
  })
})

describe("page_file() and place()", {
  it("write a page with the tags at a fixed spot", {
    file <- page_file(place(htmltools::tags$button("Go", id = "go"), "left: 5px; top: 6px;"), dir = "rtl")
    expect_true(file.exists(file))
    html <- paste(readLines(file), collapse = "\n")
    expect_match(html, "position: absolute; left: 5px; top: 6px;", fixed = TRUE)
    expect_match(html, "dir=\"rtl\"", fixed = TRUE)
  })
})

describe("the test bench's helpers", {
  it("find the bench beside the tests, and skip where it is not", {
    expect_true(dir.exists(bench_dir()))
    expect_true(file.exists(file.path(bench_dir(), "app.R")))
    skipped <- tryCatch(skip_if_no_bench(file.path(tempdir(), "no-bench-here")), skip = function(cond) cond)
    expect_s3_class(skipped, "skip")
  })

  it("write the bench's address with one tab and other settings", {
    bench <- list(url = "http://127.0.0.1:1")
    expect_identical(bench_url(bench), "http://127.0.0.1:1")
    expect_identical(bench_url(bench, "js"), "http://127.0.0.1:1/?only=js")
    expect_identical(bench_url(bench, "js", list(max_pins = 2)), "http://127.0.0.1:1/?only=js&max_pins=2")
  })

  it("read log lines with nested details as they are", {
    rows <- bench_log_rows('[{"n":1,"kind":"tip","id":"a","detail":{"state":"pinned","ids":["a"]}}]')
    expect_identical(rows[[1]]$detail$state, "pinned")
    expect_identical(rows[[1]]$detail$ids, list("a"))
  })
})

# The rule that keeps a browser test from reading the page before the change it caused has landed (#175): an action that
# changes something (a click, a key, a tap, typed text, a scroll, a resize, a focus) is not followed by a measurement
# unless the test waits for a signal first. Read as text, so it runs without a browser.
describe("the waits in the browser test files", {
  # The lines of `lines` where such an action is followed, within three lines (skipping blank lines, comments and
  # `settle()`, which says the page is quiet and not that the change happened), by a measurement with no wait between
  # and no `until =`, `$hold()` or a wait of more than 0 seconds on the action itself: as `file:line`. After an action
  # the server answers (`$click_id()`, `setInputValue`) a `$hover()` is a measurement too, not a wait: it reads the tip
  # as it is now, maybe before the answer has landed.
  unwaited_actions <- function(lines, file = "") {
    code <- sub("(^|\\s)#.*$", "", lines)
    action <- paste0(
      "press_button\\(|\\$mouse\\([^)]*(click = TRUE|, TRUE\\))|mouse_at\\([^)]*click = TRUE|",
      "\\$pin_key\\(|\\$touch_tap\\(|\\$type\\(|",
      "\\$click\\(|\\$click_id\\(|\\$click_now\\(|\\$press\\(|\\$resize\\(|\\$viewport\\(|\\$evaluate\\(.*(\\.(click|focus|draw)\\(|",
      "scrollTo|scrollBy|scrollIntoView|scrollLeft =|setInputValue)"
    )
    waited <- "wait_|\\$log_has\\(|\\$hold\\(|until = |wait = (0\\.[1-9]|[1-9])"
    hovered <- "\\$hover\\("
    server <- "\\$click_id\\(|setInputValue"
    # What reads the page's state.
    measure <- paste0(
      "box_of\\(|\\$rect\\(|\\$centre\\(|\\$reported\\(|\\$shown\\(|getBoundingClientRect|\\$evaluate\\(|",
      "expect_(true|null|equal|identical|lt|gt|lte|gte|match|no_match|false|length)\\("
    )
    # A line that is itself an action (an `evaluate()` that blurs or clicks), that only reads where the focus is (a
    # focus lands at once) or the console, or that defines a function, does not count.
    not_measure <- paste0(
      "<- function|problems\\(|activeElement|Hovercraft\\.|dispatchEvent|setInputValue|bench_close_tips\\(|",
      "\\.(click|focus|blur|draw)\\(|scrollTo|scrollBy|scrollIntoView"
    )
    found <- integer()
    for (i in seq_along(code)) {
      # For an action the page answers by itself, a hover waits for its tip; for one the server answers, it is a read.
      asked <- grepl(server, code[[i]])
      waits <- if (asked) waited else paste0(waited, "|", hovered)
      reads <- if (asked) paste0(measure, "|", hovered) else measure
      if (!grepl(action, code[[i]]) || grepl("<- function", code[[i]], fixed = TRUE) || grepl(waits, code[[i]])) {
        next
      }
      for (j in seq_len(min(3L, length(code) - i)) + i) {
        # A call that goes on over the next lines is read as one.
        next_line <- trimws(code[[j]])
        if (grepl("\\($", next_line)) {
          next_line <- trimws(paste(code[j:min(j + 2L, length(code))], collapse = " "))
        }
        if (!nzchar(next_line) || grepl("^\\w+\\$settle\\(", next_line)) {
          next
        }
        if (!grepl(waits, next_line) && grepl(reads, next_line) && !grepl(not_measure, next_line)) {
          found <- c(found, i)
        }
        break
      }
    }
    if (length(found) == 0L) character() else paste0(file, ":", found)
  }

  it("flags an action that is read before its change has landed, and not one that waits", {
    expect_identical(unwaited_actions(c("page$click_id(\"go\")", "expect_equal(box_of()$top, 1)"), "f.R"), "f.R:1")
    expect_identical(unwaited_actions(c("page$press(\"Escape\", wait = 0)", "x <- page$rect(\"#a\")")), ":1")
    expect_identical(
      unwaited_actions(c("page$resize(375, 700)", "page$settle()", "# why", "x <- page$rect(\"#a\")")),
      ":1"
    )
    expect_identical(
      unwaited_actions(c("page$click(\"#a\", until = \"x\")", "expect_equal(box_of()$top, 1)")),
      character()
    )
    expect_identical(
      unwaited_actions(c("page$press(\"p\", wait = 0.6) # nothing", "expect_equal(box_of()$top, 1)")),
      character()
    )
    expect_identical(
      unwaited_actions(c("page$press(\"m\", wait = 0)", "expect_true(page$wait_until(\"x\"))")),
      character()
    )
    expect_identical(
      unwaited_actions(c("page$press(\"Escape\", wait = 0)", "page$evaluate(\"document.activeElement.blur()\")")),
      character()
    )
    expect_identical(
      unwaited_actions(c("press_button <- function() {", "  page$mouse(1, 2, click = TRUE)", "  page$settle()", "}")),
      character()
    )
    # One case for each kind of action and measure the rule knows.
    flagged <- function(action, measure = "expect_equal(box_of()$top, 1)") {
      identical(unwaited_actions(c(action, measure)), ":1")
    }
    expect_true(flagged("page$evaluate(\"$('#t').DataTable().draw(); 0\")"))
    expect_true(flagged("page$evaluate(\"Shiny.setInputValue('a', 1)\")"))
    expect_true(flagged("page$mouse(10, 20, TRUE)"))
    expect_true(flagged("mouse_at(page, 10, 20, click = TRUE)"))
    expect_true(flagged("off$press(\"p\")"))
    expect_true(flagged("page$pin_key(\"#a\")"))
    expect_true(flagged("page$touch_tap(10, 20)"))
    expect_true(flagged("page$type(\"a\")"))
    expect_false(flagged("page$pin_key(\"#a\")", "expect_true(page$wait_pinned())"))
    # After a server call a hover reads what may not have landed; after the page's own change it waits for its tip.
    expect_identical(unwaited_actions(c("page$click_id(\"go\")", "page$settle()", "page$hover(\"#a\")")), ":1")
    expect_true(flagged("page$evaluate(\"Shiny.setInputValue('a', 1)\")", "page$hover(\"#a\")"))
    expect_false(flagged("page$click_id(\"go\", until = \"x\")", "page$hover(\"#a\")"))
    expect_false(flagged("page$click_now(\"#a\")", "expect_identical(page$hover(\"#b\"), \"B\")"))
    expect_true(flagged("page$press(\"p\")", "expect_true(page$evaluate(\"x\"))"))
    expect_true(flagged("page$press(\"p\")", "expect_null(read(\"seen\"))"))
    expect_true(flagged("page$press(\"p\")", "x <- page$shown()"))
    expect_identical(unwaited_actions(c("page$press(\"p\")", "off$settle()", "expect_equal(box_of()$top, 1)")), ":1")
    expect_false(flagged("page$press(\"p\")", "page$evaluate(\"window.scrollBy(0, 5)\")"))
    expect_true(flagged("page$press(\"p\")", "expect_equal(got$scroll, 1)"))
  })

  it("has no action that is read before its change has landed", {
    files <- list.files(testthat::test_path(), "^(test-.*-browser|helper-.*)\\.R$", full.names = TRUE)
    skip_if(length(files) == 0L, "the test files are not here")
    found <- as.character(unlist(lapply(files, function(file) {
      unwaited_actions(readLines(file, warn = FALSE), basename(file))
    })))
    expect_identical(
      found,
      character(),
      info = paste(
        "An action is followed by a measurement with no wait between. Pass `until =` (a JavaScript expression for the",
        "change), wait for a signal, or hold on purpose (`wait = 0.6` or `$hold()`, with a comment) where nothing",
        "should happen:\n",
        paste(found, collapse = "\n")
      )
    )
  })
})

# The rule that no wait is made for nothing: a page wait answers true or false, and a wait whose answer nobody reads lets
# a test go on after the limit has run out (30 s lost, and no failure). Read from the parsed code, so it runs without a
# browser and sees what a line search cannot: a call inside `expect_true(` that goes over several lines, the last
# statement of a helper (its caller reads it), the last statement of an `it()` or a `for` body (nobody does).
describe("the answers of the waits in the browser test files", {
  wait_methods <- c(
    "wait_until",
    "wait_open",
    "wait_closed",
    "wait_pinned",
    "wait_unpinned",
    "wait_shown",
    "wait_connected",
    "wait_pin_button",
    "wait_text",
    "wait_reported",
    "log_has"
  )
  # The bench helpers that give a wait's answer back.
  wait_functions <- c("bench_wait_tips", "bench_close_tips")
  # Calls whose code argument runs for its effect: its last statement's value goes nowhere.
  runs_for_effect <- c("it", "test_that", "describe", "invisible")

  # Whether `e` calls a wait: a page's wait method, a bench helper, or a helper of the file that gives one's answer.
  is_wait <- function(e, helpers = character()) {
    if (!is.call(e)) {
      return(FALSE)
    }
    fn <- e[[1]]
    if (is.symbol(fn)) {
      return(as.character(fn) %in% c(wait_functions, helpers))
    }
    is.call(fn) && identical(fn[[1]], quote(`$`)) && as.character(fn[[3]]) %in% wait_methods
  }

  # Whether the value of `e` is the answer of a wait: it is one, or the last statement of a block is, or a branch is.
  gives_wait <- function(e, helpers) {
    if (!is.call(e)) {
      return(FALSE)
    }
    name <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
    if (name == "{" && length(e) > 1L) {
      return(gives_wait(e[[length(e)]], helpers))
    }
    if (name == "if") {
      return(any(vapply(as.list(e)[-(1:2)], gives_wait, NA, helpers = helpers)))
    }
    is_wait(e, helpers)
  }

  # The functions the code defines (`name <- function() ...`) whose value is a wait's answer, found again until no more
  # turn up: a helper that calls one of them gives an answer too. A call of one of these is a wait.
  wait_helpers <- function(exprs) {
    helpers <- character()
    repeat {
      before <- length(helpers)
      visit <- function(e) {
        if (!is.call(e)) {
          return(invisible())
        }
        if (
          identical(e[[1]], quote(`<-`)) &&
            is.symbol(e[[2]]) &&
            is.call(e[[3]]) &&
            identical(e[[3]][[1]], quote(`function`))
        ) {
          if (gives_wait(e[[3]][[3]], helpers)) {
            helpers <<- union(helpers, as.character(e[[2]]))
          }
        }
        for (k in seq_along(e)) {
          if (!identical(e[[k]], quote(expr = ))) visit(e[[k]])
        }
        invisible()
      }
      for (i in seq_along(exprs)) {
        visit(exprs[[i]])
      }
      if (length(helpers) == before) {
        return(helpers)
      }
    }
  }

  # The lines (as `file:line`) of the statements in `code` that call a wait and drop its answer. `used` says whether the
  # value of an expression is read: an argument, an assignment, a condition, a `return()` and the last statement of a
  # function body read theirs; a statement of a block, a loop body and the code of an `it()` do not.
  unchecked_waits <- function(code, file = "") {
    exprs <- parse(text = code, keep.source = TRUE)
    helpers <- wait_helpers(exprs)
    found <- integer()
    walk <- function(e, used, line) {
      # An empty argument (`x[1, ]`) is not code.
      if (identical(e, quote(expr = )) || !is.call(e)) {
        return(invisible())
      }
      if (is_wait(e, helpers) && !used) {
        found <<- c(found, line)
      }
      name <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
      args <- as.list(e)[-1]
      if (name == "{") {
        refs <- attr(e, "srcref")
        for (k in seq_along(args)) {
          at <- if (length(refs) > k) refs[[k + 1L]][[1]] else line
          # Only the last statement of a block gives the block's value.
          walk(args[[k]], used = used && k == length(args), line = at)
        }
      } else if (name == "function") {
        walk(e[[3]], used = TRUE, line = line)
      } else if (name == "if") {
        walk(e[[2]], used = TRUE, line = line)
        for (k in seq_along(args)[-1]) {
          walk(args[[k]], used = used, line = line)
        }
      } else if (name %in% c("for", "while", "repeat")) {
        for (k in seq_along(args)) {
          walk(args[[k]], used = k < length(args), line = line)
        }
      } else if (name == "(") {
        walk(args[[1]], used = used, line = line)
      } else {
        for (k in seq_along(args)) {
          walk(args[[k]], used = !name %in% runs_for_effect, line = line)
        }
        if (is.call(e[[1]])) {
          walk(e[[1]], used = TRUE, line = line)
        }
      }
      invisible()
    }
    for (i in seq_along(exprs)) {
      walk(exprs[[i]], used = FALSE, line = attr(exprs, "srcref")[[i]][[1]])
    }
    if (length(found) == 0L) character() else paste0(file, ":", found)
  }

  # The unread waits of made-up code, as lines.
  unchecked <- function(...) {
    sub("^:", "", unchecked_waits(c(...)))
  }

  it("flags a wait that is a statement, and the last statement of an it() or a loop body", {
    expect_identical(unchecked("page$wait_until(\"x\")"), "1")
    expect_identical(unchecked("it(\"a\", {", "  page$hover(\"#a\")", "  page$wait_open()", "})"), "3")
    expect_identical(unchecked("for (id in ids) {", "  page$click_id(id)", "  page$wait_closed()", "}"), "3")
    expect_identical(unchecked("for (id in ids) page$wait_text(id, \"a\")"), "1")
    expect_identical(unchecked("if (ok) page$wait_pinned() else page$wait_unpinned()"), c("1", "1"))
    expect_identical(unchecked("invisible(page$wait_shown())"), "1")
    expect_identical(unchecked("page$log_has(\"tip\", \"a\")", "bench_close_tips(page)"), c("1", "2"))
    # Every wait the rule names is one the page's helpers have, and a made-up one is not.
    for (method in wait_methods) {
      expect_identical(unchecked(sprintf("page$%s()", method)), "1")
    }
    expect_identical(unchecked("page$wait_after(\"a\", \"x\")", "page$settle()", "bench_tips(page)"), character())
  })

  it("passes a wait whose answer is read", {
    expect_identical(unchecked("expect_true(page$wait_until(\"x\"))"), character())
    expect_identical(unchecked("expect_false(", "  first$wait_until(", "    \"x\"", "  )", ")"), character())
    expect_identical(unchecked("ok <- page$wait_open()"), character())
    expect_identical(unchecked("page$wait_open() -> ok"), character())
    expect_identical(unchecked("if (!page$wait_open()) stop(\"no\")"), character())
    expect_identical(unchecked("if (page$wait_open()) page$hold(1)"), character())
    expect_identical(unchecked("while (!page$wait_closed()) page$hold(1)"), character())
    expect_identical(unchecked("f(page$wait_closed(), 1)"), character())
    expect_identical(unchecked("x[page$wait_shown(), ]"), character())
    expect_identical(unchecked("expect_true(bench_wait_tips(page, \"a\"))"), character())
    expect_identical(unchecked("it(\"a\", {", "  expect_true((page$wait_open()))", "})"), character())
    # A block that is an argument gives its last statement's value to the call.
    expect_identical(unchecked("expect_no_error({", "  page$wait_open()", "})"), character())
    expect_identical(unchecked("expect_no_error({", "  page$wait_open()", "  page$hold(1)", "})"), "2")
  })

  it("passes the last statement of a function body, whose caller reads it", {
    expect_identical(
      unchecked("close_tip <- function() {", "  page$press(\"Escape\")", "  page$wait_closed()", "}"),
      character()
    )
    expect_identical(unchecked("close_tip <- function() page$wait_closed()"), character())
    expect_identical(
      unchecked(
        "close_tip <- function() {",
        "  if (x) {",
        "    return(page$wait_closed())",
        "  }",
        "  page$wait_open()",
        "}"
      ),
      character()
    )
    expect_identical(
      unchecked("close_tip <- function() {", "  page$wait_closed()", "  page$press(\"Escape\")", "}"),
      "2"
    )
    expect_identical(unchecked("lapply(ids, function(id) page$wait_text(id, \"a\"))"), character())
    expect_identical(unchecked("ready <- function(page) {", "  page$wait_open()", "  invisible()", "}"), "2")
  })

  it("has no wait in the browser test files whose answer is dropped", {
    files <- list.files(testthat::test_path(), "^(test-.*-browser|helper-.*)\\.R$", full.names = TRUE)
    skip_if(length(files) == 0L, "the test files are not here")
    found <- as.character(unlist(lapply(files, function(file) {
      unchecked_waits(readLines(file, warn = FALSE), basename(file))
    })))
    expect_identical(
      found,
      character(),
      info = paste(
        "A wait gives true or false, and one that runs out its limit says false: wrap the call in `expect_true()` (or",
        "`if`, an assignment) so the test fails when the signal never comes:\n",
        paste(found, collapse = "\n")
      )
    )
  })
})

# A page's raw input (`page$session$Input$...`) goes to the tab Chrome shows, not the tab the test means: on a tab behind
# another one Chrome answers on a throttled frame, and a hover or a click takes seconds or lands nowhere. `page$front()`
# brings the tab to the front; the helpers (`mouse()`, `press()`, `click()`) do it themselves.
describe("the raw input in the browser test files", {
  # The lines of `lines` that send raw input with no `$front()` in the three lines before it, as `file:line`.
  raw_input_behind <- function(lines, file = "") {
    code <- sub("(^|\\s)#.*$", "", lines)
    found <- integer()
    for (i in grep("\\$session\\$Input\\$", code)) {
      before <- code[seq(max(1L, i - 3L), i - 1L)]
      if (i == 1L || !any(grepl("\\$front\\(\\)", before))) {
        found <- c(found, i)
      }
    }
    if (length(found) == 0L) character() else paste0(file, ":", found)
  }

  it("flags raw input sent without bringing the tab to the front", {
    expect_identical(raw_input_behind("page$session$Input$insertText(text = \"a\")"), ":1")
    expect_identical(raw_input_behind(c("a", "b", "c", "d", "page$session$Input$dispatchKeyEvent()"), "f.R"), "f.R:5")
    expect_identical(
      raw_input_behind(c("page$front() # the tab", "x <- 1", "page$session$Input$insertText()")),
      character()
    )
    expect_identical(raw_input_behind(c("page$front()", "x", "y", "z", "page$session$Input$insertText()")), ":5")
    expect_identical(raw_input_behind("page$mouse(1, 2)"), character())
  })

  it("has no raw input in the test files that skips the front", {
    files <- list.files(testthat::test_path(), "^test-.*-browser\\.R$", full.names = TRUE)
    skip_if(length(files) == 0L, "the test files are not here")
    found <- as.character(unlist(lapply(files, function(file) {
      raw_input_behind(readLines(file, warn = FALSE), basename(file))
    })))
    expect_identical(
      found,
      character(),
      info = paste(
        "Raw input goes to the tab in front: call `page$front()` before it, or use `page$mouse()`:\n",
        paste(found, collapse = "\n")
      )
    )
  })
})

# The wait log (HOVERCRAFT_TEST_WAIT_LOG): where a run spends its waits, off unless a file is named. The page's own
# `hold()` and `settle()` lines are tested with a browser (test-helper-browser-waits-browser.R).
describe("the wait log", {
  log_lines <- function(file) {
    if (file.exists(file)) strsplit(readLines(file), "\t", fixed = TRUE) else list()
  }

  it("writes nothing unless an environment variable names a file", {
    log <- withr::local_tempfile()
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = NA)
    expect_false(wait_polls(function() FALSE, 0.02, poll = 0.01))
    expect_false(file.exists(log))
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = "")
    expect_no_error(wait_log(1, "hold"))
  })

  it("gives a line for a wait that ran out: the seconds, the kind and the line in this file that asked", {
    log <- withr::local_tempfile()
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = log)
    expect_false(wait_polls(function() FALSE, 0.05, poll = 0.01))
    lines <- log_lines(log)
    expect_length(lines, 1L)
    expect_match(lines[[1]][[1]], "^0\\.[0-9]{2}$")
    expect_identical(lines[[1]][[2]], "timeout")
    # The line is the call in the test, not the `describe()` or `it()` that holds it.
    expect_match(lines[[1]][[3]], "^test-helper-browser-support\\.R:[0-9]+$")
    asked <- readLines(testthat::test_path("test-helper-browser-support.R"))[as.integer(sub(
      ".*:",
      "",
      lines[[1]][[3]]
    ))]
    expect_match(asked, "wait_polls(function() FALSE, 0.05", fixed = TRUE)
  })

  it("leaves a wait that held within a second, and one that a log = FALSE keeps out, unwritten", {
    log <- withr::local_tempfile()
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = log)
    expect_true(wait_polls(function() TRUE, 5, poll = 0.01))
    expect_false(wait_polls(function() FALSE, 0.02, poll = 0.01, log = FALSE))
    expect_false(file.exists(log))
  })

  it("names the test that called a helper, not the helper", {
    log <- withr::local_tempfile()
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = log)
    helper_that_waits <- function() wait_polls(function() FALSE, 0.02, poll = 0.01)
    expect_false(helper_that_waits())
    asked <- readLines(testthat::test_path("test-helper-browser-support.R"))[as.integer(sub(
      ".*:",
      "",
      log_lines(log)[[1]][[3]]
    ))]
    expect_match(asked, "helper_that_waits()", fixed = TRUE)
  })

  it("passes over a test runner's own source file whose name starts with test-", {
    log <- withr::local_tempfile()
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = log)
    # testthat has an `R/test-files.R`, and its calls carry their lines when it was installed with its source kept.
    source <- srcfilecopy("testthat/R/test-files.R", "run_the_tests()")
    call <- parse(text = "run_the_tests()", keep.source = TRUE, srcfile = source)
    runner <- structure(call[[1]], srcref = attr(call, "srcref")[[1]])
    wait_log(1, "hold", calls = list(runner))
    expect_identical(log_lines(log)[[1]], c("1.00", "hold", "(no test file on the stack)"))
  })

  it("reads a stack that holds a call of a function value, as do.call() and CI's runner make", {
    log <- withr::local_tempfile()
    withr::local_envvar(HOVERCRAFT_TEST_WAIT_LOG = log)
    # A runner that calls a function value (as CI's does) puts a call whose head is not a name above the test's own.
    expect_no_error(wait_log(1, "hold", calls = list(as.call(list(function() 1)))))
    expect_identical(log_lines(log)[[1]], c("1.00", "hold", "(no test file on the stack)"))
  })
})
