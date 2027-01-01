# The browser tests' helpers, in three files:
#   helper-browser.R        the Chrome every test shares, and the limits (this file)
#   helper-browser-page.R   `local_page()`: a tab, and what a test reads, waits for and does in it
#   helper-browser-app.R    what the tab shows: a page file, a Shiny app, a server
#
# One headless Chrome per test process, shared by every browser test: each test opens its own tab (a ChromoteSession) in
# it. Starting a Chrome for every test was the main cause of flaky runs: a slow start (a busy machine, a CI runner)
# failed the test with a chromote start-up timeout that passed when the test ran alone. testthat runs the test files in
# worker processes (`Config/testthat/parallel`), and each process loads this file, so each has its own Chrome, its own
# restart count and its own close at the end.
test_browser_env <- new.env(parent = emptyenv())
test_browser_env$restarts <- 0L

# How many times a run replaces a dead Chrome. A Chrome that keeps dying (memory, a broken install) would fail every
# later test with "Chromote has been closed."; after this many replacements the browser tests skip with a message.
chrome_restart_limit <- 2L

# Milliseconds any browser test waits for a signal (a DOM state, an input value, a page load) before it fails. One
# generous limit for every wait: a wait that passes returns as soon as its signal arrives, so a long limit costs nothing
# on a fast machine. Never sleep for a fixed time instead: wait for the signal.
browser_timeout <- 30000

# The limit, in seconds, of every wait. Only a test of the helpers' own failure paths shortens it, with
# `withr::local_options(hovercraft.browser_wait = 1)`.
browser_wait <- function() getOption("hovercraft.browser_wait", browser_timeout / 1000)

# The first line of every -browser.R file: skips the file on CRAN, without Chrome, or without a package the browser
# tests need (Shiny and the packages that run an app in the background), plus the `pkgs` this file uses (`"DT"`). A skip
# that is only this file's own (the test bench's folder) goes on the next line.
skip_if_no_browser <- function(pkgs = character()) {
  testthat::skip_on_cran()
  for (pkg in c("chromote", "shiny", "bslib", "callr", "httpuv", "pkgload", "withr", pkgs)) {
    testthat::skip_if_not_installed(pkg)
  }
  testthat::skip_if(is.null(chromote::find_chrome()), "No Chrome on this machine")
}

# The Chrome shared by the tests: the running one, or a new one when its process has ended. It skips the calling test
# first on CRAN or without Chrome, so no test starts a Chrome there.
test_browser <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("chromote")
  testthat::skip_if(is.null(chromote::find_chrome()), "No Chrome on this machine")
  browser <- test_browser_env$browser
  if (!is.null(browser)) {
    problem <- chrome_problem(browser)
    if (is.null(problem)) {
      return(browser)
    }
    chrome_count_restart(problem)
    chrome_close(browser)
  }
  test_browser_env$browser <- chrome_start()
}

# Why `browser` cannot be used (a sentence), or NULL when it can.
chrome_problem <- function(browser) {
  if (!browser$is_alive()) {
    return("its process has ended")
  }
  tryCatch(
    {
      browser$check_active()
      NULL
    },
    error = function(e) conditionMessage(e)
  )
}

# Count one replacement of the Chrome, or skip the calling test when the run has used its replacements up.
chrome_count_restart <- function(problem) {
  if (test_browser_env$restarts >= chrome_restart_limit) {
    testthat::skip(paste0(
      "The shared Chrome stopped (",
      problem,
      ") after ",
      chrome_restart_limit,
      " restarts in this run; the remaining browser tests are skipped."
    ))
  }
  test_browser_env$restarts <- test_browser_env$restarts + 1L
  cli::cli_alert_warning(
    "The shared Chrome stopped ({problem}); starting a new one (restart {test_browser_env$restarts} of {chrome_restart_limit})."
  )
  invisible()
}

# Keeps a Mac's display on until this R process ends, so that a long run left alone does not put it to sleep (#527). A
# display that is already off stays off, which a Chrome started after it copes with.
keep_display_on <- function() {
  if (identical(Sys.info()[["sysname"]], "Darwin") && !isTRUE(test_browser_env$display_on)) {
    system2("caffeinate", c("-d", "-w", Sys.getpid()), wait = FALSE)
    test_browser_env$display_on <- TRUE
  }
  invisible()
}

# Start a Chrome and close it when the test process ends. Its profile is in tempdir(), so R removes it with the session
# (chromote's own keeps its profile in the user's Application Support folder), and so are Chrome's temporary files: it
# keeps them in TMPDIR and leaves folders behind, which R CMD check reports as a NOTE about the system temp directory.
# Starting Chrome can take longer than chromote's default 10 seconds on a slow runner, hence the longer timeout.
# `--disable-backgrounding-occluded-windows`: when the screen goes to sleep (a long local run left alone), Chrome counts
# its window as covered and marks every open tab hidden, which stops its animation frames: an open tab's tips never
# finish moving, and every wait after that fails until the tab closes (#409). Tabs are never covered in these tests on
# purpose, so nothing is lost. It is not enough on its own: a tab behind another one then no longer becomes hidden (#527),
# so on a Mac the display also stays on; see `keep_display_on()`.
chrome_start <- function() {
  keep_display_on()
  tmp <- file.path(tempdir(), "chrome-tmp")
  dir.create(tmp, showWarnings = FALSE)
  profile <- tempfile("hovercraft-chrome-")
  browser <- withr::with_options(
    list(chromote.timeout = 60),
    withr::with_envvar(
      c(TMPDIR = tmp),
      chromote::Chromote$new(
        browser = chromote::Chrome$new(
          args = c(
            chromote::default_chrome_args(),
            "--disable-backgrounding-occluded-windows",
            "--disable-background-timer-throttling",
            "--disable-renderer-backgrounding",
            paste0("--user-data-dir=", profile)
          )
        )
      )
    )
  )
  # Pages opened from this browser inherit the limit, in seconds, for navigation and page commands.
  browser$default_timeout <- browser_timeout / 1000
  withr::defer(chrome_close(browser), envir = testthat::teardown_env())
  browser
}

# Close a Chrome; safe when its process has gone, and an error here must not replace the error that ended the run.
chrome_close <- function(browser) {
  tryCatch(browser$close(), error = function(e) NULL)
  invisible()
}
