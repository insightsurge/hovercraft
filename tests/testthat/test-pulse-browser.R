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

describe("each look of the pulse", {
  looks <- c("glow", "ring", "halo", "dot", "underline")
  path <- page_file(
    use_hovercraft(),
    Map(function(look, top) pulse_item(look, top, pulse = look), looks, seq(60L, by = 80L, length.out = length(looks)))
  )
  page <- local_page(path, environment())
  # The animations that run on the item and on its ::before.
  moving <- function(id) {
    page$evaluate(sprintf(
      paste0(
        "(() => { const el = document.getElementById('%s');",
        " return [el.getAnimations({ subtree: true }).length, getComputedStyle(el, '::before').animationName]; })()"
      ),
      id
    ))
  }
  style_of <- function(id, pseudo = "") {
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const s = getComputedStyle(document.getElementById('%s'), %s);",
        " return JSON.stringify({ animation: s.animationName, shadow: s.boxShadow, outline: s.outlineStyle,",
        " bg: s.backgroundColor, content: s.content }); })()"
      ),
      id,
      jsonlite::toJSON(pseudo, auto_unbox = TRUE)
    )))
  }

  it("moves, each in its own way", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('ring').getAnimations().length > 0"))
    for (look in looks) {
      expect_true(
        page$wait_until(sprintf("document.getElementById('%s').getAnimations({ subtree: true }).length > 0", look)),
        info = look
      )
    }
    expect_match(style_of("ring")$animation, "ring", fixed = TRUE)
    expect_match(style_of("halo")$animation, "halo", fixed = TRUE)
    expect_match(style_of("dot", "::before")$animation, "dot", fixed = TRUE)
    expect_match(style_of("underline", "::before")$animation, "underline", fixed = TRUE)
    expect_identical(page$evaluate("document.getElementById('dot').getAttribute('data-hovercraft-pulse-shape')"), "dot")
  })

  it("holds still under reduced motion, with the look kept", {
    page$emulate("prefers-reduced-motion", "reduce")
    expect_identical(style_of("ring")$animation, "none")
    expect_identical(style_of("ring")$outline, "solid")
    expect_identical(style_of("halo")$animation, "none")
    expect_false(identical(style_of("halo")$shadow, "none"))
    expect_identical(style_of("dot", "::before")$animation, "none")
    expect_identical(style_of("underline", "::before")$animation, "none")
    expect_false(identical(style_of("underline", "::before")$bg, "rgba(0, 0, 0, 0)"))
    page$emulate("prefers-reduced-motion", "no-preference")
  })

  it("draws in the system's highlight under forced colours", {
    page$emulate("forced-colors", "active")
    expect_identical(style_of("ring")$outline, "solid")
    expect_identical(style_of("halo")$outline, "solid")
    expect_identical(style_of("halo")$shadow, "none")
    expect_identical(style_of("dot", "::before")$content, "\"\"")
    page$emulate("forced-colors", "none")
  })

  it("stops with the item's tip, as the glow does", {
    page$hover("#ring")
    expect_true(page$wait_until("document.getElementById('ring').getAnimations().length === 0"))
    expect_true(page$wait_until("document.getElementById('dot').getAnimations({ subtree: true }).length > 0"))
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("the look from a style", {
  path <- page_file(
    use_hovercraft(style = tip_style(pulse = "halo")),
    pulse_item("page", 60L, pulse = TRUE),
    pulse_item("tag", 140L, pulse = TRUE, style = tip_style(pulse = "dot")),
    pulse_item("own", 220L, pulse = "underline", style = tip_style(pulse = "dot")),
    pulse_item("off", 300L)
  )
  page <- local_page(path, environment())
  shape <- function(id) {
    page$evaluate(sprintf("document.getElementById('%s').getAttribute('data-hovercraft-pulse-shape')", id))
  }

  it("is the page's, the tag's over it, and the item's own over both; a style turns nothing on", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(
      "document.getElementById('page').getAttribute('data-hovercraft-pulse-shape') === 'halo'"
    ))
    expect_identical(shape("tag"), "dot")
    expect_identical(shape("own"), "underline")
    expect_false(page$evaluate("document.getElementById('off').hasAttribute('data-hovercraft-pulse-shape')"))
  })
})

describe("the look a preset carries", {
  # The layer is told that modern carries a ring and lively a dot, as a preset file with a `pulse` key would.
  local_mocked_bindings(tip_pulse_preset_looks = function() list(modern = "ring", lively = "dot"))
  item <- function(id, top, ..., style = NULL) pulse_item(id, top, pulse = TRUE, style = style, ...)
  path <- page_file(
    use_hovercraft(style = "modern"),
    item("page", 60L),
    item("tag", 140L, style = "lively"),
    item("own", 220L, style = tip_style("lively", pulse = "underline")),
    item("none", 300L, style = "none"),
    item("sober", 380L, style = "sober")
  )
  page <- local_page(path, environment())
  shape <- function(id) {
    page$evaluate(sprintf("document.getElementById('%s').getAttribute('data-hovercraft-pulse-shape')", id))
  }

  it("is the nearest element's: the page's preset, a tag's preset over it, a style over a preset", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(
      "document.getElementById('page').getAttribute('data-hovercraft-pulse-shape') === 'ring'"
    ))
    expect_identical(shape("tag"), "dot")
    expect_identical(shape("own"), "underline")
  })

  it("says nothing for a preset that carries none, or none, and the walk goes on to the page's", {
    expect_identical(shape("none"), "ring")
    expect_identical(shape("sober"), "ring")
  })
})

describe("the nearest look across presets and styles", {
  local_mocked_bindings(tip_pulse_preset_looks = function() list(modern = "ring", lively = "dot"))
  wrap <- function(id, style, top, inner = NULL) {
    place(
      htmltools::tags$div(
        id = paste0(id, "_box"),
        `data-hovercraft-tip-preset` = style,
        pulse_item(id, 0L, pulse = TRUE)
      ),
      sprintf("top: %dpx; left: 300px;", top)
    )
  }
  path <- page_file(
    use_hovercraft(style = tip_style(pulse = "halo")),
    wrap("under_lively", "lively", 60L),
    wrap("under_sober", "sober", 140L),
    wrap("own", "lively", 220L)
  )
  page <- local_page(path, environment())
  shape <- function(id) {
    page$evaluate(sprintf("document.getElementById('%s').getAttribute('data-hovercraft-pulse-shape')", id))
  }

  it("takes a preset on an ancestor over the page's style, and the page's style where the preset carries none", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(
      "document.getElementById('under_lively').getAttribute('data-hovercraft-pulse-shape') === 'dot'"
    ))
    expect_identical(shape("under_sober"), "halo")
  })

  it("follows a preset that changes later", {
    page$evaluate(paste0(
      "document.getElementById('own_box').setAttribute(",
      jsonlite::toJSON(tip_attribute("preset"), auto_unbox = TRUE),
      ", 'modern')"
    ))
    expect_true(page$wait_until(
      "document.getElementById('own').getAttribute('data-hovercraft-pulse-shape') === 'ring'"
    ))
  })
})

describe("the look a disabled control's wrapper carries", {
  local_mocked_bindings(tip_pulse_preset_looks = function() list(lively = "dot"))
  path <- page_file(
    use_hovercraft(),
    place(
      tip_on(
        htmltools::tags$button(id = "off", "Run", disabled = NA),
        "Not yet",
        when_disabled = "Pick data first",
        pulse = TRUE,
        style = "lively"
      ),
      "top: 60px; left: 300px;"
    )
  )
  page <- local_page(path, environment())

  it("is the preset's, found from the control through the wrapper", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('off').getAttribute('data-hovercraft-pulse-shape') === 'dot'"))
  })
})
