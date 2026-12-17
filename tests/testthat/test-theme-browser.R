skip_if_no_browser()

# One page with a theme: a tip's fill and words in light mode, then after the page's own data-bs-theme says dark.
theme_page <- function(dir, theme) {
  page <- bslib::page_fluid(
    use_hovercraft(style = theme),
    tip_on(htmltools::tags$button(id = "go", "Run"), "Runs the check")
  )
  path <- file.path(dir, "page.html")
  htmltools::save_html(page, path)
  path
}

describe("a themed page", {
  dir <- withr::local_tempdir()
  theme <- tip_theme(
    light = list(bg = "#1b3a6b", text = "#ffffff", radius = 9),
    dark = list(bg = "#9ec5fe", text = "#0b1f3a")
  )
  page <- local_page(theme_page(dir, theme), environment())
  look <- function() {
    jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const t = document.querySelector('.%s:not([hidden])'); const s = getComputedStyle(t); return JSON.stringify({ bg: s.backgroundColor, ink: s.color, radius: s.borderTopLeftRadius }); })()",
      tip_names()$css
    )))
  }

  it("draws the tip in the theme's light colours and corner", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_identical(page$hover("#go"), "Runs the check")
    got <- look()
    expect_identical(got$bg, "rgb(27, 58, 107)")
    expect_identical(got$ink, "rgb(255, 255, 255)")
    expect_identical(got$radius, "9px")
  })

  it("draws it in the dark colours once the page says dark, as bslib's input_dark_mode() does", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark')")
    page$hover("#go")
    got <- look()
    expect_identical(got$bg, "rgb(158, 197, 254)")
    expect_identical(got$ink, "rgb(11, 31, 58)")
    expect_identical(got$radius, "9px")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a page with no theme", {
  dir <- withr::local_tempdir()
  page <- local_page(theme_page(dir, NULL), environment())

  it("keeps the engine's own colours: the page's text colour as the fill", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    page$hover("#go")
    bg <- page$evaluate(sprintf(
      "getComputedStyle(document.querySelector('.%s:not([hidden])')).backgroundColor",
      tip_names()$css
    ))
    expect_match(bg, "^rgb\\(")
    expect_false(identical(bg, "rgb(27, 58, 107)"))
  })
})

# The More button sits beside the tip box, so a theme given to one tag reaches it only through more.js, which copies the
# `more` block and the accent from the box. A tag with no theme keeps the tip's own words.
describe("a theme's more block and accent on the More button", {
  boxed <- tip_theme(
    mode = "light",
    more = tip_rect(fill = "#fef3c7", colour = "#7c2d12", border = "#7c2d12", radius = 8)
  )
  accented <- tip_theme(mode = "light", base = tip_base(accent = "#0f766e"))
  path <- page_file(
    use_hovercraft(),
    place(
      tip_on(htmltools::tags$button(id = "boxed", "Boxed"), "Short", more = "Long words", style = boxed),
      "left: 40px; top: 40px;"
    ),
    place(
      tip_on(htmltools::tags$button(id = "accent", "Accent"), "Short", more = "Long words", style = accented),
      "left: 40px; top: 300px;"
    ),
    place(
      tip_on(htmltools::tags$button(id = "plain", "Plain"), "Short", more = "Long words"),
      "left: 40px; top: 560px;"
    )
  )
  page <- local_page(path, environment())
  button <- "document.querySelector('.hovercraft-more-strip-hint:not([hidden]) .hovercraft-more-strip-button')"
  look <- function() {
    jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const s = getComputedStyle(%s); return JSON.stringify({ ink: s.color, bg: s.backgroundColor, edge: s.borderTopColor, radius: s.borderTopLeftRadius }); })()",
      button
    )))
  }
  ink_is <- function(rgb) {
    page$wait_until(sprintf("!!%s && getComputedStyle(%s).color === '%s'", button, button, rgb))
  }

  it("draws the button in the tag's more block", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    page$hover("#boxed")
    expect_true(ink_is("rgb(124, 45, 18)"))
    got <- look()
    expect_identical(got$bg, "rgb(254, 243, 199)")
    expect_identical(got$edge, "rgb(124, 45, 18)")
    expect_identical(got$radius, "8px")
  })

  it("gives the button the accent when the theme sets no more block, and the box's own fill", {
    page$hover("#accent")
    expect_true(ink_is("rgb(15, 118, 110)"))
    expect_identical(look()$radius, "4px")
  })

  it("keeps the tip's own words on a tag with no theme", {
    page$hover("#plain")
    tip_ink <- page$evaluate(sprintf(
      "getComputedStyle(document.querySelector('.%s:not([hidden])')).color",
      tip_names()$css
    ))
    expect_true(ink_is(tip_ink))
    expect_identical(look()$radius, "4px")
    # The strip sits outside the box, so it is given the tip's typeface and size, not the page's.
    fonts <- jsonlite::fromJSON(page$evaluate(sprintf(
      "JSON.stringify([getComputedStyle(document.querySelector('.%s:not([hidden])')).fontFamily, getComputedStyle(%s.parentNode).fontFamily])",
      tip_names()$css,
      button
    )))
    expect_identical(fonts[[2]], fonts[[1]])
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

# The foot and the output are drawn by hovercraft's own stylesheet, so a theme's `foot` and `output` blocks show on a
# tip as soon as the theme is on the page.
block_app <- function(themed) {
  theme <- if (themed) {
    tip_theme(
      mode = "light",
      base = tip_base(muted = "#475569"),
      foot = tip_font(colour = "#0f766e", size = 15, weight = 700, case = "upper", tracking = 0.1),
      output = tip_rect(
        fill = "#f1f5f9",
        colour = "#111111",
        border = "#94a3b8",
        radius = 6,
        padding = 8,
        font = tip_font(style = "italic")
      )
    )
  }
  ui <- shiny::fluidPage(
    use_hovercraft(style = theme),
    tip_define(
      card = tip_template(head = tip_title("{{ label }}"), body = tip_output("note"), foot = tip_text("Source: audit"))
    ),
    shiny::textOutput("note"),
    tip_on(shiny::actionButton("go", "Run"), template = "card", record = list(label = "Check"), id = "go_tip")
  )
  shiny::shinyApp(ui, function(input, output, session) {
    output$note <- shiny::renderText("Ready")
  })
}

# The computed style of the open tip, its foot and its output.
block_look <- function(page) {
  jsonlite::fromJSON(page$evaluate(sprintf(
    "(() => { const tip = document.querySelector('.%s:not([hidden])'); const pick = (node) => { const s = getComputedStyle(node); return { ink: s.color, bg: s.backgroundColor, size: s.fontSize, weight: s.fontWeight, style: s.fontStyle, textCase: s.textTransform, tracking: s.letterSpacing, pad: s.paddingTop, edge: s.borderTopWidth, edgeInk: s.borderTopColor, radius: s.borderTopLeftRadius }; }; return JSON.stringify({ tip: pick(tip), foot: pick(tip.querySelector('.hc-slot-divider + .hc-tip-group')), output: pick(tip.querySelector('.hc-output')) }); })()",
    tip_names()$css
  )))
}

block_open <- function(page) {
  page$hover("#go")
  page$wait_until(sprintf("document.querySelector('.%s:not([hidden]) .hc-output #note') !== null", tip_names()$css))
}

describe("a theme's foot and output blocks", {
  app <- start_app(block_app, themed = TRUE)
  page <- local_page(app$url, environment())

  it("draws the foot and the output as the theme says", {
    expect_true(page$wait_connected())
    expect_true(block_open(page))
    got <- block_look(page)
    expect_identical(got$foot$ink, "rgb(15, 118, 110)")
    expect_identical(got$foot$size, "15px")
    expect_identical(got$foot$weight, "700")
    expect_identical(got$foot$textCase, "uppercase")
    expect_identical(got$foot$tracking, "1.5px")
    expect_identical(got$output$bg, "rgb(241, 245, 249)")
    expect_identical(got$output$ink, "rgb(17, 17, 17)")
    expect_identical(got$output$edge, "1px")
    expect_identical(got$output$edgeInk, "rgb(148, 163, 184)")
    expect_identical(got$output$radius, "6px")
    expect_identical(got$output$pad, "8px")
    expect_identical(got$output$style, "italic")
    # The words an output shows while it loads take the output's own, which read on its fill.
    expect_identical(
      page$evaluate("getComputedStyle(document.querySelector('.hc-tip .hc-output-loading')).color"),
      "rgb(17, 17, 17)"
    )
  })

  it("holds a block's size to 12 pixels at least", {
    # tip_font() refuses a size under 12 px; a theme written by hand, or an em size, can still ask for less.
    page$evaluate("document.body.style.setProperty('--hovercraft-tip-output-size', '8px')")
    expect_true(block_open(page))
    expect_identical(block_look(page)$output$size, "12px")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("the foot and the output with no theme", {
  app <- start_app(block_app, themed = FALSE)
  page <- local_page(app$url, environment())

  it("draws them as before: quiet words a little smaller, and an output with no box", {
    expect_true(page$wait_connected())
    expect_true(block_open(page))
    got <- block_look(page)
    size <- function(x) as.numeric(sub("px$", "", x))
    expect_equal(size(got$foot$size), size(got$tip$size) * 0.92, tolerance = 0.01)
    expect_identical(got$foot$weight, got$tip$weight)
    expect_identical(got$foot$textCase, "none")
    expect_identical(got$output$bg, "rgba(0, 0, 0, 0)")
    expect_identical(got$output$ink, got$tip$ink)
    expect_identical(got$output$size, got$tip$size)
    expect_identical(got$output$edge, "0px")
    expect_identical(got$output$pad, "0px")
    expect_identical(got$output$radius, "0px")
  })

  it("takes the foot's words from the theme's muted colour", {
    page$evaluate("document.body.style.setProperty('--hovercraft-tip-muted', '#475569')")
    expect_true(block_open(page))
    expect_identical(block_look(page)$foot$ink, "rgb(71, 85, 105)")
  })
})

describe("a title's kicker and meta", {
  dir <- withr::local_tempdir()
  page_of <- function() {
    theme <- tip_theme(
      mode = "light",
      kicker = tip_font(colour = "#0f766e", case = "upper"),
      meta = tip_font(colour = "#7c2d12", style = "italic")
    )
    page <- bslib::page_fluid(
      use_hovercraft(style = theme),
      tip_on(
        htmltools::tags$button(id = "go", "Run"),
        template = tip_template(tip_title("Median wait", kicker = "{{ area }}", meta = "Updated {{ day }}")),
        record = list(area = "Coast", day = "Monday")
      )
    )
    path <- file.path(dir, "page.html")
    htmltools::save_html(page, path)
    path
  }
  page <- local_page(page_of(), environment())

  it("show above and under the title, styled by their blocks", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    page$hover("#go")
    css <- tip_names()$css
    got <- jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const t = document.querySelector('.%1$s:not([hidden])'); const pick = (part) => { const n = t.querySelector('.%1$s-' + part); const s = getComputedStyle(n); return { words: n.textContent, ink: s.color, style: s.fontStyle, textCase: s.textTransform, top: n.getBoundingClientRect().top }; }; return JSON.stringify({ kicker: pick('kicker'), title: pick('title'), meta: pick('meta') }); })()",
      css
    )))
    expect_identical(c(got$kicker$words, got$meta$words), c("Coast", "Updated Monday"))
    expect_lt(got$kicker$top, got$title$top)
    expect_lt(got$title$top, got$meta$top)
    expect_identical(c(got$kicker$ink, got$kicker$textCase), c("rgb(15, 118, 110)", "uppercase"))
    expect_identical(c(got$meta$ink, got$meta$style), c("rgb(124, 45, 18)", "italic"))
    expect_identical(page$problems(), character())
  })
})

describe("a theme's blocks beside the text block, a status badge and More", {
  theme <- tip_theme(
    text = tip_font(colour = "#111827", size = 16),
    foot = tip_font(colour = "#0f766e", size = 13),
    badge = tip_rect(fill = "#f5d0fe", colour = "#3b0764")
  )
  path <- page_file(
    use_hovercraft(style = theme),
    place(
      tip_on(
        htmltools::tags$button(id = "go", "Run"),
        template = tip_template(body = tip_badge("Done", status = "success"), foot = tip_text("Source: audit")),
        record = list(run = 1)
      ),
      "left: 40px; top: 40px;"
    ),
    place(
      tip_on(htmltools::tags$button(id = "plain", "Plain"), "Short", more = "Long words"),
      "left: 40px; top: 400px;"
    )
  )
  page <- local_page(path, environment())
  css <- tip_names()$css
  look <- function(selector) {
    jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const s = getComputedStyle(document.querySelector('%s')); return JSON.stringify({ ink: s.color, bg: s.backgroundColor, size: s.fontSize }); })()",
      selector
    )))
  }

  it("draws the foot's words in the foot block, not the text block", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    page$hover("#go")
    got <- look(sprintf(".%s:not([hidden]) .hc-slot-divider + .hc-tip-group .%s-text", css, css))
    expect_identical(c(got$ink, got$size), c("rgb(15, 118, 110)", "13px"))
  })

  it("keeps the badge block's colours on a badge with a status, in dark mode too", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark')")
    page$hover("#go")
    got <- look(sprintf(".%s:not([hidden]) .%s-badge", css, css))
    expect_identical(c(got$ink, got$bg), c("rgb(59, 7, 100)", "rgb(245, 208, 254)"))
  })

  it("holds More's button to 12 pixels at least", {
    page$hover("#plain")
    button <- ".hovercraft-more-strip-hint:not([hidden]) .hovercraft-more-strip-button"
    expect_true(page$wait_until(sprintf("!!document.querySelector('%s')", button)))
    expect_identical(look(button)$size, "12px")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a status badge under a preset", {
  path <- page_file(
    use_hovercraft(style = "modern"),
    place(
      tip_on(
        htmltools::tags$button(id = "go", "Run"),
        template = tip_template(body = tip_badge("Failed", status = "danger")),
        record = list(run = 1)
      ),
      "left: 40px; top: 40px;"
    )
  )
  page <- local_page(path, environment())

  it("takes the status's colours, not the preset's", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    page$hover("#go")
    got <- jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const s = getComputedStyle(document.querySelector('.%1$s:not([hidden]) .%1$s-badge')); return JSON.stringify([s.color, s.backgroundColor]); })()",
      tip_names()$css
    )))
    expect_identical(got, c("rgb(88, 21, 28)", "rgb(248, 215, 218)"))
  })
})
