skip_if_not(identical(Sys.getenv("EXTENDED_TESTS"), "true"), "an extended test")

# The slow part of test-book.R: the book's server run through every combination of every section's choices, for the
# code each section shows and the figure it draws. The book is an app for readers, not package code, so CRAN does not
# run these; full-tests and coverage run them on every pull request (tests/README.md). The loaders are in
# helper-book.R.

# Running the book's server runs its tip_define() calls, which register templates in this R process; forget them when
# this file ends, so a later test file starts with none.
withr::defer(reset_templates())

describe("what each section's code uses", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  book <- load_book()
  ids <- book$book_sections$id

  it("uses, for some of its choices, every export and argument its section lists", {
    # Each section's choices are set in turn, every combination, and the code it shows is kept (plate_code() keeps it
    # in the session). The table sections show their code without DT or reactable, so this runs without them.
    seen <- new.env()
    shiny::testServer(book$book_server, {
      session$setInputs(page_mode = "light", book_ready = 1)
      for (id in ids) {
        choices <- section_choices(book, id)
        grid <- if (length(choices)) expand.grid(choices, stringsAsFactors = FALSE) else data.frame(x = 1)[, 0]
        for (i in seq_len(nrow(grid))) {
          do.call(session$setInputs, as.list(grid[i, , drop = FALSE]))
        }
      }
      seen$code <- as.list(session$userData$book_code)
    })
    args <- book$book_rd_args()
    real <- book$book_rd_names(args)
    content <- unique(args$fn[args$content_dots])
    # One expectation each for all sections, named "section: fn(arg)", so a long list never hits testthat's cap on
    # failures and hides the tests after it.
    unused <- removed <- character()
    named <- function(id, items) if (length(items)) paste0(id, ": ", items)
    for (i in seq_along(ids)) {
      uses <- unique(unlist(lapply(seen$code[[ids[[i]]]], code_uses, content = content)))
      unused <- c(unused, named(ids[[i]], setdiff(book$book_sections$covers[[i]], uses)))
      removed <- c(removed, named(ids[[i]], setdiff(uses, real)))
    }
    # A section that lists an argument its code never uses fails here: show it in the code, or take it off the list
    # in inst/book/R/contents.R.
    expect_identical(unused, character())
    # And no section's code calls an argument the package no longer has (one a function's empty `...` would swallow).
    expect_identical(removed, character())
  })
})

describe("the book's server", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("reactable")
  book <- load_book()
  page <- as.character(htmltools::renderTags(book$book_page(book$book_query(list())))$html)
  html <- function(x) if (is.null(x)) "" else paste(x$html, collapse = "\n")

  it("draws every section's figure for every combination of its choices, with no error", {
    # testServer runs its code in an environment of its own: the figures are kept in this one.
    seen <- new.env()
    seen$drawn <- character()
    shiny::testServer(book$book_server, {
      session$setInputs(page_mode = "light", book_ready = 1)
      for (id in book$book_sections$id) {
        choices <- section_choices(book, id)
        grid <- if (length(choices)) expand.grid(choices, stringsAsFactors = FALSE) else data.frame(x = 1)[, 0]
        for (i in seq_len(max(1L, nrow(grid)))) {
          if (length(choices)) {
            do.call(session$setInputs, as.list(grid[i, , drop = FALSE]))
          }
          figure <- html(output[[paste0(id, "_figure")]])
          notes <- html(output[[paste0(id, "_notes")]])
          what <- paste(id, if (length(choices)) paste(grid[i, ], collapse = " / "))
          expect_no_match(notes, "is-error", fixed = TRUE, info = what)
          # The one section whose figure warns on purpose: colours that fail the contrast check.
          if (id != "colours") {
            expect_no_match(notes, "Warning:", fixed = TRUE, info = what)
          }
          if (i == 1L) seen$drawn <- c(seen$drawn, figure)
        }
      }
      # The hint, pin and copy inputs a reader sends, and a hand tick, reach the observers.
      session$setInputs(
        visits_hint = list(state = "shown", by = "reader"),
        hero_copy = list(ok = TRUE, by = "reader"),
        col_wait_min_pin = list(state = "pinned", by = "reader"),
        region_north_pin = list(state = "pinned", by = "reader"),
        onboarding_hint = list(state = "shown", by = "host", via = "command"),
        srv_show = 1,
        book_tick = list(plate = "tables", i = 0, on = TRUE)
      )
    })
    # Every test step's target is in the page or in a figure the server draws.
    all <- paste(c(page, seen$drawn), collapse = "\n")
    for (id in book$book_sections$id) {
      for (target in vapply(section_get(book, id, "%s_steps")(), function(x) x$target, "")) {
        # The first part of each selector: an element id, or a tip id in the engine's attribute.
        first <- sub(" .*$", "", target)
        found <- if (startsWith(first, "#")) {
          grepl(paste0(" id=\"", substring(first, 2), "\""), all, fixed = TRUE)
        } else {
          grepl(sub("^\\[(.*)\\]$", "\\1", first), all, fixed = TRUE)
        }
        expect_true(found, info = paste(id, target))
      }
    }
  })
})
