skip_if_no_browser()

pulse_item <- function(id, top, ..., style = NULL) {
  place(
    tip_on(
      htmltools::tags$button(id = id, id),
      "Words about this item.",
      id = paste0(id, "_tip"),
      style = style,
      ...
    ),
    sprintf("top: %dpx; left: 300px;", top)
  )
}
pulse_state <- function(page, id) {
  page$evaluate(sprintf(
    "document.getElementById('%s').hasAttribute(%s) ? 'seen' : document.getElementById('%s').getAttribute(%s)",
    id,
    jsonlite::toJSON(tip_pulse_seen_attribute(), auto_unbox = TRUE),
    id,
    jsonlite::toJSON(tip_pulse_attribute(), auto_unbox = TRUE)
  ))
}
glowing <- function(page, id) {
  page$evaluate(sprintf("document.getElementById('%s').getAnimations().length > 0", id))
}

describe("pulse = TRUE", {
  path <- page_file(
    use_hovercraft(),
    pulse_item("a", 60L, pulse = TRUE),
    pulse_item("b", 140L, pulse = TRUE),
    pulse_item("c", 220L, pulse = TRUE),
    pulse_item("quiet", 300L)
  )
  page <- local_page(path, environment())

  it("glows the marked items at once, each at its own point of the beat, and leaves the others", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('a').getAnimations().length > 0"))
    expect_true(glowing(page, "c"))
    expect_false(glowing(page, "quiet"))
    delays <- jsonlite::fromJSON(page$evaluate(
      "JSON.stringify(['a', 'b', 'c'].map((id) => getComputedStyle(document.getElementById(id)).animationDelay))"
    ))
    expect_equal(length(unique(delays)), 3L)
    expect_true(all(grepl("^-?[0-9.]+s$", delays)))
    expect_true(all(startsWith(delays, "-") | delays == "0s"))
  })

  it("stops an item's glow when its tip opens under the pointer, and not the others'", {
    page$hover("#a")
    expect_true(page$wait_until("document.getElementById('a').getAnimations().length === 0"))
    expect_identical(pulse_state(page, "a"), "seen")
    # R's attribute is left as it was written.
    expect_identical(
      page$evaluate(sprintf(
        "document.getElementById('a').getAttribute(%s)",
        jsonlite::toJSON(tip_pulse_attribute(), auto_unbox = TRUE)
      )),
      "true"
    )
    expect_true(glowing(page, "b"))
  })

  it("stops on keyboard focus that opens the tip", {
    page$evaluate("document.getElementById('b').focus(); 0")
    page$press("Tab", shift = TRUE, wait = 0)
    page$press("Tab", wait = 0)
    expect_true(page$wait_until("document.getElementById('b').getAnimations().length === 0"))
  })

  it("stays stopped when the item is drawn again on a new element with the same tip id", {
    page$evaluate(paste0(
      "(() => { const old = document.getElementById('a'); const fresh = old.cloneNode(true);",
      " fresh.setAttribute(",
      jsonlite::toJSON(tip_pulse_attribute(), auto_unbox = TRUE),
      ", 'true');",
      " old.replaceWith(fresh); })()"
    ))
    page$settle()
    expect_false(glowing(page, "a"))
    expect_identical(pulse_state(page, "a"), "seen")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("the glow's colour and its fallbacks", {
  path <- page_file(
    use_hovercraft(style = "lively"),
    pulse_item("go", 60L, pulse = TRUE)
  )
  page <- local_page(path, environment())
  ink <- function() {
    page$evaluate("getComputedStyle(document.getElementById('go')).getPropertyValue('--hc-pulse-ink').trim()")
  }

  it("is the preset's accent, in the page's dark mode too", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_identical(ink(), "#6d28d9")
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark')")
    expect_identical(ink(), "#c4b5fd")
    page$evaluate("document.documentElement.removeAttribute('data-bs-theme')")
  })

  it("is the nearest preset's accent, the item's over the page's", {
    page$evaluate(paste0(
      "document.getElementById('go').setAttribute(",
      jsonlite::toJSON(tip_attribute("preset"), auto_unbox = TRUE),
      ", 'modern')"
    ))
    expect_identical(ink(), "#1d4ed8")
    page$evaluate(paste0(
      "document.getElementById('go').setAttribute(",
      jsonlite::toJSON(tip_attribute("preset"), auto_unbox = TRUE),
      ", 'none')"
    ))
    expect_match(ink(), "^#(1c64d6|0d6efd)$")
  })

  it("holds a still glow under reduced motion", {
    page$emulate("prefers-reduced-motion", "reduce")
    got <- page$evaluate(
      "(() => { const s = getComputedStyle(document.getElementById('go')); return s.animationName + '|' + (s.boxShadow !== 'none'); })()"
    )
    expect_identical(got, "none|true")
    page$emulate("prefers-reduced-motion", "no-preference")
  })

  it("is an outline in the system's highlight colour under forced colours", {
    page$emulate("forced-colors", "active")
    got <- page$evaluate(
      "(() => { const s = getComputedStyle(document.getElementById('go')); return s.animationName + '|' + s.outlineStyle + '|' + s.outlineWidth; })()"
    )
    expect_identical(got, "none|solid|2px")
    page$emulate("forced-colors", "none")
  })
})

describe("pulse on a control that is disabled", {
  path <- page_file(
    use_hovercraft(),
    place(
      tip_on(
        htmltools::tags$button(id = "off", "Run", disabled = NA),
        "Not yet",
        when_disabled = "Pick data first",
        pulse = TRUE
      ),
      "top: 60px; left: 300px;"
    )
  )
  page <- local_page(path, environment())

  it("stops when the tip that explains it opens", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('off').getAnimations().length > 0"))
    page$hover(".hovercraft-when-disabled")
    expect_true(page$wait_until("document.getElementById('off').getAnimations().length === 0"))
  })
})

describe("pulse on the rows of a table", {
  skip_if_not_installed("DT")
  data <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  table <- tip_table(
    DT::datatable(data, rownames = FALSE, options = list(dom = "t")),
    rows = tip_spec("{{ team }}", pulse = TRUE)
  )
  path <- page_file(use_hovercraft(), table)
  page <- local_page(path, environment())
  row <- function(n) sprintf("table.dataTable tbody tr:nth-child(%d)", n)
  state <- function(n) {
    page$evaluate(sprintf(
      "document.querySelector('%s').getAttribute(%s)",
      row(n),
      jsonlite::toJSON(tip_pulse_attribute(), auto_unbox = TRUE)
    ))
  }

  it("stops one row's glow when its tip opens, and not the other's", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s')?.getAttribute('%s') === 'true'",
      row(1L),
      tip_pulse_attribute()
    )))
    page$hover(paste(row(1L), "td:nth-child(1)"))
    expect_true(page$wait_until(sprintf(
      "document.querySelector('%s').hasAttribute('%s')",
      row(1L),
      tip_pulse_seen_attribute()
    )))
    expect_false(page$evaluate(sprintf(
      "document.querySelector('%s').hasAttribute('%s')",
      row(2L),
      tip_pulse_seen_attribute()
    )))
    # The attribute a table writes is never overwritten, so it has nothing to write again.
    expect_identical(state(1L), "true")
    expect_identical(state(2L), "true")
  })
})
