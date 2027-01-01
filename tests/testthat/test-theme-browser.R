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

# The More button sits beside the tip box, so a theme given to one tag reaches it only through more.js, which copies the
# `more` block and the accent from the box. A tag with no theme keeps the tip's own words.
describe("a theme's more block and accent on the More button", {
  boxed <- tip_theme(
    mode = "light",
    more = tip_box(fill = "#fef3c7", colour = "#7c2d12", border = "#7c2d12", radius = 8)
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
  button <- "document.querySelector('.hc-more-strip-hint:not([hidden]) .hc-more-strip-button')"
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
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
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
      engine_names()$css
    ))
    expect_true(ink_is(tip_ink))
    expect_identical(look()$radius, "4px")
    # The strip sits outside the box, so it is given the tip's typeface and size, not the page's.
    fonts <- jsonlite::fromJSON(page$evaluate(sprintf(
      "JSON.stringify([getComputedStyle(document.querySelector('.%s:not([hidden])')).fontFamily, getComputedStyle(%s.parentNode).fontFamily])",
      engine_names()$css,
      button
    )))
    expect_identical(fonts[[2]], fonts[[1]])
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
      output = tip_box(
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
    engine_names()$css
  )))
}

block_open <- function(page) {
  page$hover("#go")
  page$wait_until(sprintf("document.querySelector('.%s:not([hidden]) .hc-output #note') !== null", engine_names()$css))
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
    page$evaluate("document.body.style.setProperty('--hc-tip-output-size', '8px')")
    expect_true(block_open(page))
    expect_identical(block_look(page)$output$size, "12px")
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
    page$evaluate("document.body.style.setProperty('--hc-tip-muted', '#475569')")
    expect_true(block_open(page))
    expect_identical(block_look(page)$foot$ink, "rgb(71, 85, 105)")
  })
})

describe("a theme's blocks beside the text block, a status badge and More", {
  theme <- tip_theme(
    text = tip_font(colour = "#111827", size = 16),
    foot = tip_font(colour = "#0f766e", size = 13),
    badge = tip_box(fill = "#f5d0fe", colour = "#3b0764")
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
  css <- engine_names()$css
  look <- function(selector) {
    jsonlite::fromJSON(page$evaluate(sprintf(
      "(() => { const s = getComputedStyle(document.querySelector('%s')); return JSON.stringify({ ink: s.color, bg: s.backgroundColor, size: s.fontSize }); })()",
      selector
    )))
  }

  it("draws the foot's words in the foot block, not the text block", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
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
    button <- ".hc-more-strip-hint:not([hidden]) .hc-more-strip-button"
    expect_true(page$wait_until(sprintf("!!document.querySelector('%s')", button)))
    expect_identical(look(button)$size, "12px")
  })
})
