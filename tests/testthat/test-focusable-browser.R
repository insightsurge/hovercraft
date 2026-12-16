skip_if_no_browser()

# tip_on(focusable = TRUE) in a real browser: Tab reaches a tipped span and its tip shows; the same span without it is
# not a tab stop, so Tab passes it by.
tags <- htmltools::tags

describe("tip_on(focusable = TRUE)", {
  path <- page_file(
    tags$button("Before", id = "before"),
    tip_on(tags$span("Baseline", id = "stop", role = "button"), "The first screening value", focusable = TRUE),
    suppressWarnings(
      tip_on(tags$span("Week 4", id = "plain", role = "button"), "The fourth week"),
      classes = "hovercraft_warning_focus"
    ),
    tags$button("After", id = "after")
  )
  page <- local_page(path, environment())
  expect_true(page$wait_until("document.getElementById('after') !== null"))

  it("lets Tab reach a tipped span, and its tip shows on that focus", {
    page$evaluate("document.getElementById('before').focus()")
    page$press("Tab", wait = 0)
    expect_true(page$wait_shown("The first screening value"))
    expect_identical(page$evaluate("document.activeElement.id"), "stop")
  })

  it("leaves a span without it out of the tab order", {
    page$evaluate("document.getElementById('stop').focus()")
    page$press("Tab", until = "document.activeElement.id === 'after'")
    expect_identical(page$evaluate("document.activeElement.id"), "after")
  })

  it("logs no error in the page", {
    expect_identical(page$problems(), character())
  })
})
