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

# The colour of a dot is its ::before background, which no animation changes, so it reads as the colour drawn.
dot_colour <- function(page, id) {
  page$evaluate(sprintf("getComputedStyle(document.getElementById('%s'), '::before').backgroundColor", id))
}
pulse_dark <- function(page, dark = TRUE) {
  page$evaluate(sprintf(
    "document.documentElement.setAttribute('data-bs-theme', '%s')",
    if (dark) "dark" else "light"
  ))
}
pulse_theme <- function(light, dark = NULL) {
  tip_style(theme = tip_theme(pulse = c(light, dark = dark)))
}

describe("the pulse's own colour", {
  path <- page_file(
    use_hovercraft(style = pulse_theme("#c026d3", "#f0abfc")),
    pulse_item("page", 60L, pulse = "dot"),
    pulse_item("tag", 140L, pulse = "dot", style = pulse_theme("#0891b2")),
    pulse_item("both", 220L, pulse = "dot", style = tip_style(class = "x")),
    pulse_item("preset", 380L, pulse = "dot", style = "modern"),
    pulse_item("off", 300L)
  )
  page <- local_page(path, environment())

  it("is the page's pulse role, the tag's over it, and a tag with no pulse role takes the page's", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('page').getAnimations({ subtree: true }).length > 0"))
    expect_identical(dot_colour(page, "page"), "rgb(192, 38, 211)")
    expect_identical(dot_colour(page, "tag"), "rgb(8, 145, 178)")
    expect_identical(dot_colour(page, "both"), "rgb(192, 38, 211)")
  })

  it("beats the accent of a preset on a nearer element, as a theme's accent does (documented)", {
    expect_identical(dot_colour(page, "preset"), "rgb(192, 38, 211)")
  })

  it("takes the dark value when the page is dark, and the light one again after", {
    pulse_dark(page)
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('page'), '::before').backgroundColor === 'rgb(240, 171, 252)'"
    ))
    # The tag gave only a light value, which holds in dark mode too.
    expect_identical(dot_colour(page, "tag"), "rgb(8, 145, 178)")
    pulse_dark(page, FALSE)
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('page'), '::before').backgroundColor === 'rgb(192, 38, 211)'"
    ))
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("the pulse's colour without a pulse role", {
  path <- page_file(
    use_hovercraft(),
    pulse_item("plain", 60L, pulse = "dot"),
    pulse_item("preset", 140L, pulse = "dot", style = "modern")
  )
  page <- local_page(path, environment())

  it("keeps the accent colour as before: the preset's, else Bootstrap's", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('plain').getAnimations({ subtree: true }).length > 0"))
    expect_identical(dot_colour(page, "plain"), "rgb(28, 100, 214)")
    expect_identical(dot_colour(page, "preset"), "rgb(29, 78, 216)")
  })
})

describe("the pulse's colour over a theme's accent", {
  path <- page_file(
    use_hovercraft(style = tip_style(theme = list("--hovercraft-tip-accent" = "#16a34a"))),
    pulse_item("accent", 60L, pulse = "dot"),
    pulse_item("role", 140L, pulse = "dot", style = pulse_theme("#c026d3"))
  )
  page <- local_page(path, environment())

  it("keeps the accent where there is no pulse role, and the role wins where there is one", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('accent').getAnimations({ subtree: true }).length > 0"))
    expect_identical(dot_colour(page, "accent"), "rgb(22, 163, 74)")
    expect_identical(dot_colour(page, "role"), "rgb(192, 38, 211)")
  })
})

describe("the pulse's colour from options(hovercraft.style)", {
  withr::local_options(hovercraft.style = pulse_theme("#c026d3", "#f0abfc"))
  path <- page_file(
    use_hovercraft(),
    pulse_item("option", 60L, pulse = "dot"),
    pulse_item("tag", 140L, pulse = "dot", style = pulse_theme("#0891b2", "#67e8f9"))
  )
  page <- local_page(path, environment())

  it("is the option's, in light and dark, and a tag's role beats it", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('option'), '::before').backgroundColor === 'rgb(192, 38, 211)'"
    ))
    expect_identical(dot_colour(page, "tag"), "rgb(8, 145, 178)")
    pulse_dark(page)
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('option'), '::before').backgroundColor === 'rgb(240, 171, 252)'"
    ))
    expect_identical(dot_colour(page, "tag"), "rgb(103, 232, 249)")
  })
})

describe("a page's light-only pulse role and the option's light and dark ones", {
  withr::local_options(hovercraft.style = pulse_theme("#c026d3", "#f0abfc"))
  path <- page_file(
    use_hovercraft(style = tip_style(theme = tip_theme(light = list(pulse = "#16a34a")))),
    pulse_item("item", 60L, pulse = "dot")
  )
  page <- local_page(path, environment())

  it("keeps the page's light value in dark mode: the page's call beats the option, even its dark value", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('item'), '::before').backgroundColor === 'rgb(22, 163, 74)'"
    ))
    pulse_dark(page)
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    expect_identical(dot_colour(page, "item"), "rgb(22, 163, 74)")
  })
})

describe("the page's pulse colour over the option's", {
  withr::local_options(hovercraft.style = pulse_theme("#c026d3"))
  path <- page_file(use_hovercraft(style = pulse_theme("#16a34a")), pulse_item("item", 60L, pulse = "dot"))
  page <- local_page(path, environment())

  it("is the page's call that wins", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('item'), '::before').backgroundColor === 'rgb(22, 163, 74)'"
    ))
  })
})

# The time one cycle of an item's pulse takes, in seconds: its own animation, or its ::before's.
cycle <- function(page, id, pseudo = "") {
  as.numeric(sub(
    "s$",
    "",
    page$evaluate(sprintf(
      "getComputedStyle(document.getElementById('%s'), %s).animationDuration",
      id,
      jsonlite::toJSON(pseudo, auto_unbox = TRUE)
    ))
  ))
}
# Each look's time today, and the pseudo-element it runs on.
pulse_times <- list(
  glow = list(seconds = 2.2, pseudo = ""),
  ring = list(seconds = 1.4, pseudo = ""),
  halo = list(seconds = 1.4, pseudo = ""),
  dot = list(seconds = 1.8, pseudo = "::before"),
  underline = list(seconds = 1.9, pseudo = "::before")
)

describe("the pulse's speed", {
  items <- function(prefix, top, style = NULL) {
    lapply(seq_along(pulse_times), function(i) {
      pulse_item(
        paste0(prefix, names(pulse_times)[[i]]),
        top + 80L * (i - 1L),
        pulse = names(pulse_times)[[i]],
        style = style
      )
    })
  }
  path <- page_file(use_hovercraft(), items("", 40L))
  page <- local_page(path, environment())

  it("gives every look its own time when no speed is set", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('glow').getAnimations().length > 0"))
    for (look in names(pulse_times)) {
      expect_equal(cycle(page, look, pulse_times[[look]]$pseudo), pulse_times[[look]]$seconds, info = look)
    }
  })
})

describe("the pulse's speed from a page", {
  look_item <- function(look, top, ..., style = NULL) pulse_item(look, top, pulse = look, style = style, ...)
  path <- page_file(
    use_hovercraft(style = tip_motion(speed = "slow")),
    look_item("glow", 20L),
    look_item("ring", 100L),
    look_item("halo", 180L),
    look_item("dot", 260L),
    look_item("underline", 340L),
    pulse_item("fast_tag", 420L, pulse = "ring", style = tip_motion(speed = "fast")),
    pulse_item("normal_tag", 500L, pulse = "ring", style = tip_motion(speed = "normal"))
  )
  page <- local_page(path, environment())
  slow <- 1.8

  it("slows every look by the engine's slow, from the page's tip_motion(speed =)", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('glow').getAnimations().length > 0"))
    for (look in names(pulse_times)) {
      expect_equal(cycle(page, look, pulse_times[[look]]$pseudo), pulse_times[[look]]$seconds * slow, info = look)
    }
  })

  it("is the tag's own over the page's: fast, or normal, which is today's time", {
    expect_equal(cycle(page, "fast_tag"), 1.4 * 0.6)
    expect_equal(cycle(page, "normal_tag"), 1.4)
  })

  it("follows a speed that changes later, and the stagger's delay changes with the cycle", {
    delay <- function(id) {
      as.numeric(sub(
        "s$",
        "",
        page$evaluate(sprintf("getComputedStyle(document.getElementById('%s')).animationDelay", id))
      ))
    }
    before <- delay("ring")
    expect_true(before < 0)
    page$evaluate(paste0(
      "document.documentElement.setAttribute(",
      jsonlite::toJSON(tip_pulse_speed_attribute(), auto_unbox = TRUE),
      ", 'fast')"
    ))
    expect_true(page$wait_until(
      "getComputedStyle(document.getElementById('ring')).animationDuration === '0.84s'"
    ))
    expect_equal(cycle(page, "glow"), 2.2 * 0.6)
    # From slow (1.8) to fast (0.6): the cycle is a third as long, and so is the delay.
    expect_equal(delay("ring"), before * 0.6 / 1.8)
  })

  it("holds the pulse still under reduced motion, whatever the speed", {
    page$emulate("prefers-reduced-motion", "reduce")
    for (look in c("glow", "ring", "halo")) {
      expect_identical(
        page$evaluate(sprintf("getComputedStyle(document.getElementById('%s')).animationName", look)),
        "none"
      )
    }
    for (look in c("dot", "underline")) {
      expect_identical(
        page$evaluate(sprintf("getComputedStyle(document.getElementById('%s'), '::before').animationName", look)),
        "none"
      )
    }
    page$emulate("prefers-reduced-motion", "no-preference")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("the speed a preset carries", {
  # The page says `normal` itself, so a preset's own speed on a nearer element is what changes a time.
  path <- page_file(
    use_hovercraft(style = tip_motion(speed = "normal")),
    pulse_item("dense", 60L, pulse = "ring", style = "dense"),
    pulse_item("editorial", 140L, pulse = "ring", style = "editorial"),
    pulse_item("sober", 220L, pulse = "ring", style = "sober"),
    pulse_item("set", 300L, pulse = "ring", style = tip_style("dense", motion = tip_motion(speed = "slow")))
  )
  page <- local_page(path, environment())

  it("is the nearest element's: a preset with a speed over the page's, a style over the preset on one element", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('dense').getAnimations().length > 0"))
    expect_equal(cycle(page, "dense"), 1.4 * 0.6)
    expect_equal(cycle(page, "editorial"), 1.4 * 1.8)
    expect_equal(cycle(page, "set"), 1.4 * 1.8)
  })

  it("says nothing for a preset that carries none, and the walk goes on to the page's", {
    expect_equal(cycle(page, "sober"), 1.4)
  })
})

describe("the page's preset over the option's speed", {
  withr::local_options(hovercraft.style = tip_motion(speed = "slow"))
  path <- page_file(use_hovercraft(style = "dense"), pulse_item("item", 60L, pulse = "ring"))
  page <- local_page(path, environment())

  it("is the page's call that wins: the preset's fast, not the option's slow", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("getComputedStyle(document.getElementById('item')).animationDuration === '0.84s'"))
  })
})

# The smallest gap between the points of a cycle that items start at, as shares of the cycle, round the circle.
smallest_gap <- function(page, ids) {
  got <- jsonlite::fromJSON(page$evaluate(sprintf(
    paste0(
      "JSON.stringify([%s].map((id) => { const s = getComputedStyle(document.getElementById(id));",
      " return [parseFloat(s.animationDelay), parseFloat(s.animationDuration)]; }))"
    ),
    paste0("'", ids, "'", collapse = ", ")
  )))
  phase <- sort((-got[, 1] / got[, 2]) %% 1)
  min(diff(phase), 1 - max(phase) + min(phase))
}

describe("the stagger of items that start together", {
  speeds <- c("fast", "normal", "slow")
  # Five items at each speed, in page order, so each group takes the five beats of the stagger once.
  items <- unlist(
    lapply(seq_along(speeds), function(group) {
      lapply(1:5, function(k) {
        place(
          tip_on(
            htmltools::tags$button(id = paste0(speeds[[group]], k), "x"),
            "Words",
            id = paste0(speeds[[group]], k, "_tip"),
            pulse = "ring",
            style = tip_motion(speed = speeds[[group]])
          ),
          sprintf("top: %dpx; left: %dpx;", 20L + 60L * (k - 1L), 40L + 200L * (group - 1L))
        )
      })
    }),
    recursive = FALSE
  )
  path <- do.call(page_file, c(list(use_hovercraft()), items))
  page <- local_page(path, environment())

  it("keeps the five glows spread round the cycle at fast, normal and slow", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('slow5').getAnimations().length > 0"))
    for (speed in speeds) {
      gap <- smallest_gap(page, paste0(speed, 1:5))
      # Five evenly spread points are 0.2 apart; the stagger's own are 0.14 at least. Clumped ones are under 0.05.
      expect_true(gap > 0.1, info = paste(speed, round(gap, 3)))
    }
  })
})

describe("the pulse's speed from options(hovercraft.style)", {
  withr::local_options(hovercraft.style = tip_motion(speed = "fast"))
  path <- page_file(
    use_hovercraft(),
    pulse_item("option", 60L, pulse = "ring"),
    pulse_item("tag", 140L, pulse = "ring", style = tip_motion(speed = "slow"))
  )
  page <- local_page(path, environment())

  it("is the option's, and a tag's own over it", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("getComputedStyle(document.getElementById('option')).animationDuration === '0.84s'"))
    expect_equal(cycle(page, "tag"), 1.4 * 1.8)
  })
})
