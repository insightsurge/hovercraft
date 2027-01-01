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

# The rules of .agents/rules/tests-browser.md that a script can read. Each one stands for a kind of test that failed on
# one machine and not on another, or said nothing (#479).
describe("the browser test files", {
  # Every `it()` opens a page or drives one, so the number of them is the time a run takes. Raise this only with the
  # reason in the pull request: a new setting is a row in test-looks-browser.R, not a test.
  browser_test_limit <- 530L

  # What a helper already does: a pattern over the code of a file (its comments left out) and what to write instead.
  by_hand <- c(
    "expect_true\\(\\s*\\w+\\$wait_" = "the wait on its own: it fails by itself",
    "wait_until\\(\\s*\"!*document\\.(querySelector|getElementById)\\('[^']*'\\)( [!=]== null)?\"" = "wait_for() or wait_gone()",
    "wait_until\\(\\s*\"document\\.querySelectorAll\\('[^']*'\\)\\.length (===|>=) \\d+\"" = "wait_count()",
    "(hc-tip|%s|-pin)\\S*:not\\(\\[hidden\\]\\)" = "<tip>, <hint> or <pin> for the tips on show",
    "with_attrs\\(" = "<attr:id> as it is: the page fills it in",
    "fromJSON\\(\\s*\\w+\\$evaluate\\(" = "read()",
    "Hovercraft\\.close\\(\\)" = "close_all()",
    "Hovercraft\\.pin\\(document\\.\\w+\\('[^']*'\\), \\{ by: 'reader', via: 'key'" = "pin()",
    "evaluate\\(\\s*\"document\\.activeElement\\??\\.blur\\(\\)(; 0)?\"" = "blur()",
    "scrollIntoView" = "scroll_to()"
  )

  # What the lines of one file break, as "file:line: what".
  broken_rules <- function(lines, file = "test-x-browser.R") {
    found <- function(at, what) if (length(at)) sprintf("%s:%d: %s", file, at, what)
    code <- sub("^\\s*#.*$", "", lines)
    commented <- grepl("#", lines, fixed = TRUE) | c(FALSE, grepl("#", utils::head(lines, -1L), fixed = TRUE))
    says_nothing <- "^\\s*it\\(\"(starts( and connects)?|has no console error|leaves the console without errors)\""
    whole <- paste(code, collapse = "\n")
    repeated <- lapply(names(by_hand), function(pattern) {
      at <- gregexpr(pattern, whole, perl = TRUE)[[1]]
      before <- vapply(at[at > 0L], function(last) substr(whole, 1L, last), "")
      found(lengths(regmatches(before, gregexpr("\n", before))) + 1L, paste("use", by_hand[[pattern]]))
    })
    c(
      if (!any(grepl("^skip_if_no_browser\\(", lines))) paste0(file, ": starts without skip_if_no_browser()"),
      found(grep("performance\\.now|system\\.time\\(", code), "measures the machine's time"),
      found(which(grepl("\\$hold\\(", code) & !commented), "a hold() with no comment that says what must not happen"),
      found(
        which(grepl("real_time = TRUE", code, fixed = TRUE) & !commented),
        "real time with no comment that says why"
      ),
      found(grep(says_nothing, code), "every page already checks that it loads and logs no error"),
      unlist(repeated)
    )
  }

  # Every function the code gives a name, as its code: `c("file: name()" = "x + 1")`.
  named_functions <- function(lines, file) {
    got <- character()
    walk <- function(x) {
      if (!is.call(x)) {
        return(invisible())
      }
      if (identical(x[[1]], quote(`<-`)) && is.call(x[[3]]) && identical(x[[3]][[1]], quote(`function`))) {
        got[[paste0(file, ": ", deparse(x[[2]])[[1]], "()")]] <<- paste(
          c(names(x[[3]][[2]]), deparse(x[[3]][[3]])),
          collapse = "\n"
        )
      }
      lapply(as.list(x), function(part) if (!missing(part)) walk(part))
      invisible()
    }
    lapply(as.list(parse(text = lines, keep.source = FALSE)), walk)
    got
  }

  it("keep the rules a script can read, and stay under the limit on their number", {
    files <- setdiff(
      list.files(test_path("."), "^test-.*-browser[.]R$", full.names = TRUE),
      list.files(test_path("."), "^test-helper-", full.names = TRUE)
    )
    skip_if(length(files) == 0L, "the test files are not here")
    lines <- lapply(files, readLines, encoding = "UTF-8")
    broken <- unlist(Map(broken_rules, lines, basename(files)), use.names = FALSE)
    expect_identical(broken %||% character(), character())
    expect_lte(sum(grepl("^\\s*it\\(", unlist(lines))), browser_test_limit)
  })

  it("name no function that another browser test file has too: it goes in the helpers", {
    files <- list.files(test_path("."), "^test-.*-browser[.]R$", full.names = TRUE)
    skip_if(length(files) == 0L, "the test files are not here")
    made <- unlist(unname(Map(
      function(file) named_functions(readLines(file, encoding = "UTF-8"), basename(file)),
      files
    )))
    twice <- made[made %in% made[duplicated(made)]]
    expect_identical(unname(split(names(twice), twice)), list())
  })

  it("are told where they break one", {
    lines <- c(
      "it(\"starts\", {",
      "  page$hold(0.5)",
      "  x <- performance.now()",
      "  # nothing may open",
      "  page$hold(1)"
    )
    expect_identical(
      broken_rules(lines),
      c(
        "test-x-browser.R: starts without skip_if_no_browser()",
        "test-x-browser.R:3: measures the machine's time",
        "test-x-browser.R:2: a hold() with no comment that says what must not happen",
        "test-x-browser.R:1: every page already checks that it loads and logs no error"
      )
    )
    lines <- c(
      "skip_if_no_browser()",
      "expect_true(page$wait_open())",
      "page$wait_until(",
      "  \"document.getElementById('a') !== null\"",
      ")",
      "page$text(\".hc-tip-pin:not([hidden])\")"
    )
    expect_identical(
      broken_rules(lines),
      c(
        "test-x-browser.R:2: use the wait on its own: it fails by itself",
        "test-x-browser.R:3: use wait_for() or wait_gone()",
        "test-x-browser.R:6: use <tip>, <hint> or <pin> for the tips on show"
      )
    )
    expect_identical(named_functions("a <- function(x) x + 1", "f"), c("f: a()" = "x\nx + 1"))
  })
})
