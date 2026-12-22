skip_if_no_browser()

# Every block of a tip takes its theme value on the drawn page (#300): the colours and weights a theme gives each block
# reach the computed style of the element that block draws, in light and in dark, when the theme is given to the page,
# to one tag and to a table row. The check reads computed styles, not the variables.

# Each block with the element it draws (inside the hint's box), and the computed properties a theme sets on it, as the
# light and the dark value. Colours are hex; the page reads them back as `rgb()`.
block_specs <- list(
  list(block = "heading", select = ".hc-tip-heading", prop = "backgroundColor", light = "#fef3c7", dark = "#422006"),
  list(block = "kicker", select = ".hc-tip-kicker", prop = "color", light = "#0f766e", dark = "#5eead4"),
  list(block = "kicker", select = ".hc-tip-kicker", prop = "fontWeight", light = "800", dark = "800"),
  list(block = "title", select = ".hc-tip-title", prop = "color", light = "#7c2d12", dark = "#fdba74"),
  list(block = "title", select = ".hc-tip-title", prop = "fontWeight", light = "700", dark = "700"),
  list(block = "meta", select = ".hc-tip-meta", prop = "color", light = "#1d4ed8", dark = "#93c5fd"),
  list(block = "meta", select = ".hc-tip-meta", prop = "fontWeight", light = "300", dark = "300"),
  list(block = "text", select = ".hc-tip-text", prop = "color", light = "#14532d", dark = "#86efac"),
  list(block = "text", select = ".hc-tip-text", prop = "fontWeight", light = "500", dark = "500"),
  list(block = "badge", select = ".hc-tip-badge", prop = "color", light = "#5b21b6", dark = "#c4b5fd"),
  list(block = "badge", select = ".hc-tip-badge", prop = "backgroundColor", light = "#ede9fe", dark = "#2e1065"),
  list(block = "label", select = ".hc-tip-fields dt", prop = "color", light = "#9d174d", dark = "#f9a8d4"),
  list(block = "label", select = ".hc-tip-fields dt", prop = "fontWeight", light = "600", dark = "600"),
  list(block = "value", select = ".hc-tip-fields dd", prop = "color", light = "#164e63", dark = "#67e8f9"),
  list(block = "value", select = ".hc-tip-fields dd", prop = "fontWeight", light = "900", dark = "900"),
  list(block = "code", select = ".hc-tip-code pre", prop = "backgroundColor", light = "#e2e8f0", dark = "#1e293b"),
  list(block = "code", select = ".hc-tip-code pre", prop = "color", light = "#0f172a", dark = "#e2e8f0"),
  list(
    block = "foot",
    select = ".hc-slot-divider + .hc-tip-group",
    prop = "color",
    light = "#854d0e",
    dark = "#fde047"
  ),
  list(
    block = "foot",
    select = ".hc-slot-divider + .hc-tip-group .hc-tip-text",
    prop = "color",
    light = "#854d0e",
    dark = "#fde047"
  ),
  list(block = "buttons", select = ".hc-tip-handle", prop = "color", light = "#166534", dark = "#86efac"),
  list(block = "buttons", select = ".hc-tip-handle", prop = "backgroundColor", light = "#dcfce7", dark = "#052e16"),
  list(block = "more", select = ".hc-more-slot", prop = "color", light = "#991b1b", dark = "#fca5a5"),
  list(block = "more", select = ".hc-more-slot", prop = "backgroundColor", light = "#fee2e2", dark = "#450a0a")
)

# The theme that gives each block the values in `block_specs`.
blocks_theme <- function() {
  at <- function(block, prop) {
    spec <- Filter(function(s) identical(c(s$block, s$prop), c(block, prop)), block_specs)[[1]]
    c(spec$light, dark = spec$dark)
  }
  weight <- function(block) as.numeric(at(block, "fontWeight")[[1]])
  suppressWarnings(tip_theme(
    heading = tip_box(fill = at("heading", "backgroundColor")),
    kicker = tip_font(colour = at("kicker", "color"), weight = weight("kicker")),
    title = tip_font(colour = at("title", "color"), weight = weight("title")),
    meta = tip_font(colour = at("meta", "color"), weight = weight("meta")),
    text = tip_font(colour = at("text", "color"), weight = weight("text")),
    badge = tip_box(fill = at("badge", "backgroundColor"), colour = at("badge", "color")),
    label = tip_font(colour = at("label", "color"), weight = weight("label")),
    value = tip_font(colour = at("value", "color"), weight = weight("value")),
    code = tip_box(fill = at("code", "backgroundColor"), colour = at("code", "color")),
    foot = tip_font(colour = at("foot", "color")),
    buttons = tip_box(fill = at("buttons", "backgroundColor"), colour = at("buttons", "color")),
    more = tip_box(fill = at("more", "backgroundColor"), colour = at("more", "color"))
  ))
}

# One tip with a block of every kind.
blocks_template <- function() {
  tip_template(
    tip_title("{{ t }}", kicker = "{{ k }}", meta = "{{ m }}"),
    tip_text("Words of the text"),
    tip_badge("Done", status = "success"),
    tip_fields(Label = "{{ v }}"),
    tip_code("c"),
    foot = tip_text("Foot words")
  )
}
blocks_record <- list(t = "Title", k = "Kicker", m = "Meta", v = "Value", c = "x <- 1")

rgb_of <- function(hex) paste0("rgb(", paste(grDevices::col2rgb(hex), collapse = ", "), ")")

# What each spec reads in the open hint, as one named vector.
drawn <- function(page, pinned = FALSE) {
  css <- engine_names()$css
  # A pinned tip has Close where the hint has the pin handle, and its own box.
  specs <- lapply(block_specs, function(s) {
    list(select = if (pinned) sub("hc-tip-handle", "hc-tip-close", s$select, fixed = TRUE) else s$select, prop = s$prop)
  })
  box <- if (pinned) sprintf(".%s-pin:not([hidden])", css) else sprintf(".%s:not(.%s-pin):not([hidden])", css, css)
  got <- jsonlite::fromJSON(page$evaluate(sprintf(
    paste0(
      "(() => { const box = document.querySelector('%s');",
      " return JSON.stringify(%s.map((s) => { const el = box.querySelector(s.select);",
      " return el ? getComputedStyle(el)[s.prop] : null; })); })()"
    ),
    box,
    jsonlite::toJSON(specs, auto_unbox = TRUE)
  )))
  stats::setNames(
    vapply(got, function(x) if (is.null(x)) NA_character_ else as.character(x), ""),
    vapply(block_specs, function(s) paste(s$block, s$prop, sub("^.*? ", "", s$select)), "")
  )
}
expected <- function(mode) {
  stats::setNames(
    vapply(
      block_specs,
      function(s) {
        value <- s[[mode]]
        if (startsWith(value, "#")) rgb_of(value) else value
      },
      ""
    ),
    vapply(block_specs, function(s) paste(s$block, s$prop, sub("^.*? ", "", s$select)), "")
  )
}

# Closes any tip, sets the page's mode, opens the tip with `open()` and compares what is drawn with what the theme says.
check_modes <- function(page, open, pin = FALSE) {
  for (mode in c("light", "dark")) {
    page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
    page$mouse(1, 1)
    expect_true(bench_close_tips(page))
    open()
    expect_true(page$wait_until(sprintf(
      "!!document.querySelector('.%s:not(.%s-pin):not([hidden]) .hc-tip-code pre')",
      engine_names()$css,
      engine_names()$css
    )))
    expect_identical(drawn(page), expected(mode), label = paste("the drawn blocks,", mode))
    if (pin) {
      page$press("p", wait = 0)
      expect_true(page$wait_pinned())
      expect_true(page$wait_until(sprintf(
        "!!document.querySelector('.%s-pin:not([hidden]) .hc-tip-code pre')",
        engine_names()$css
      )))
      page$settle()
      expect_identical(drawn(page, pinned = TRUE), expected(mode), label = paste("the pinned blocks,", mode))
      page$press("Escape", wait = 0)
      expect_true(page$wait_unpinned())
    }
  }
}

item <- function(...) {
  place(
    tip_on(
      htmltools::tags$button(id = "go", "Go"),
      template = blocks_template(),
      record = blocks_record,
      pin = TRUE,
      more = tip_more("Long form words.", where = "top"),
      ...
    ),
    "top: 40px; left: 300px;"
  )
}

describe("a theme's block values on the drawn tip, given to the page", {
  page <- local_page(page_file(use_hovercraft(style = blocks_theme()), item()), environment())

  it("reach the computed style of every block, in light and dark", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_modes(page, function() page$hover("#go"), pin = TRUE)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a theme's block values on the drawn tip, given to one tag", {
  page <- local_page(page_file(use_hovercraft(), item(style = blocks_theme())), environment())

  it("reach the computed style of every block, in light and dark", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_modes(page, function() page$hover("#go"))
  })
})

describe("a theme's block values on the drawn tip, given to a table row", {
  skip_if_not_installed("DT")
  data <- data.frame(t = "Title", k = "Kicker", m = "Meta", v = "Value", c = "x <- 1")
  table <- tip_table(
    DT::datatable(data, rownames = FALSE, options = list(dom = "t")),
    rows = tip_spec(
      blocks_template(),
      pin = TRUE,
      more = tip_more("Long form words.", where = "top"),
      style = blocks_theme()
    ),
    id = "blocks"
  )
  page <- local_page(page_file(use_hovercraft(), table), environment())

  it("reach the computed style of every block, in light and dark", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_modes(page, function() page$hover("table.dataTable tbody tr:nth-child(1) td:nth-child(1)"))
  })
})

# The edge's width and the padding of the tip box (#430), in whole pixels: Chrome draws a 1.5px edge as 1px.
measure_theme <- function() tip_theme(base = tip_base(border_width = 3, padding = 9, padding_x = 21))
check_measures <- function(page, open) {
  for (mode in c("light", "dark")) {
    page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
    page$mouse(1, 1)
    expect_true(bench_close_tips(page))
    open()
    got <- jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const s = getComputedStyle(document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])'));",
        " return JSON.stringify([s.borderTopWidth, s.borderLeftWidth, s.paddingTop, s.paddingBottom, s.paddingLeft,",
        " s.paddingRight]); })()"
      ),
      engine_names()$css
    )))
    expect_identical(got, c("3px", "3px", "9px", "9px", "21px", "21px"), label = paste("the edge and padding,", mode))
  }
}

describe("a theme's edge width and padding on the drawn tip (#430)", {
  it("reach the box, given to the page, in light and dark", {
    page <- local_page(page_file(use_hovercraft(style = measure_theme()), item()), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_measures(page, function() page$hover("#go"))
  })

  it("reach the box, given to one tag, in light and dark", {
    page <- local_page(page_file(use_hovercraft(), item(style = measure_theme())), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_measures(page, function() page$hover("#go"))
  })

  it("reach the box, given to a table row, in light and dark", {
    skip_if_not_installed("DT")
    data <- data.frame(t = "Title", k = "Kicker", m = "Meta", v = "Value", c = "x <- 1")
    table <- tip_table(
      DT::datatable(data, rownames = FALSE, options = list(dom = "t")),
      rows = tip_spec(blocks_template(), style = measure_theme()),
      id = "measures"
    )
    page <- local_page(page_file(use_hovercraft(), table), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_measures(page, function() page$hover("table.dataTable tbody tr:nth-child(1) td:nth-child(1)"))
  })
})

# The tip's shadow (the `shadow` role, `--hc-tip-shadow`, #300) reaches the box the page draws, in light and dark.
shadow_theme <- function() {
  tip_theme(
    light = list(shadow = "0 0 0 3px rgba(255, 0, 0, 0.5)"),
    dark = list(shadow = "0 0 0 4px rgba(0, 255, 0, 0.5)")
  )
}
shadow_drawn <- function(page) {
  page$evaluate(sprintf(
    "getComputedStyle(document.querySelector('.%s:not(.%s-pin):not([hidden])')).boxShadow",
    engine_names()$css,
    engine_names()$css
  ))
}
check_shadow <- function(page, open) {
  want <- c(light = "rgba(255, 0, 0, 0.5) 0px 0px 0px 3px", dark = "rgba(0, 255, 0, 0.5) 0px 0px 0px 4px")
  for (mode in c("light", "dark")) {
    page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
    page$mouse(1, 1)
    expect_true(bench_close_tips(page))
    open()
    expect_identical(shadow_drawn(page), want[[mode]], label = paste("the shadow,", mode))
  }
}

describe("a theme's shadow on the drawn tip", {
  it("reaches the box, given to the page, in light and dark", {
    page <- local_page(page_file(use_hovercraft(style = shadow_theme()), item()), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_shadow(page, function() page$hover("#go"))
  })

  it("reaches the box, given to one tag, in light and dark", {
    page <- local_page(page_file(use_hovercraft(), item(style = shadow_theme())), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_shadow(page, function() page$hover("#go"))
  })

  it("reaches the box, given to a table row, in light and dark", {
    skip_if_not_installed("DT")
    data <- data.frame(t = "Title", k = "Kicker", m = "Meta", v = "Value", c = "x <- 1")
    table <- tip_table(
      DT::datatable(data, rownames = FALSE, options = list(dom = "t")),
      rows = tip_spec(blocks_template(), style = shadow_theme()),
      id = "shadows"
    )
    page <- local_page(page_file(use_hovercraft(), table), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    check_shadow(page, function() page$hover("table.dataTable tbody tr:nth-child(1) td:nth-child(1)"))
  })
})

# Inner shadows (tip_base(inset_shadow = ), #518) and the tip's own shadow are one CSS list on the box, where the word
# `none` would make the browser drop them all.
inset_line <- "rgb(15, 118, 110) 0px 0px 0px 2px inset"
no_outer <- "rgba(0, 0, 0, 0) 0px 0px 0px 0px"
inset_base <- function(...) tip_theme(base = tip_base(inset_shadow = "inset 0 0 0 2px #0f766e", ...))

describe("a theme's inner shadow on the drawn tip (#518)", {
  drawn_on <- function(style, page_style = NULL) {
    page <- local_page(page_file(use_hovercraft(style = page_style), item(style = style)), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    page$hover("#go")
    shadow_drawn(page)
  }

  it("is drawn beside the tip's shadow, and alone where that is none, with a preset and without one", {
    outer <- "0 0 0 3px rgba(255, 0, 0, 0.5)"
    expect_identical(drawn_on(inset_base(shadow = outer)), paste0(inset_line, ", rgba(255, 0, 0, 0.5) 0px 0px 0px 3px"))
    alone <- paste0(inset_line, ", ", no_outer)
    expect_identical(drawn_on(inset_base(shadow = "none")), alone)
    expect_identical(drawn_on(tip_style("sober", theme = inset_base(shadow = "none"))), alone)
    # The contrast preset has no shadow of its own.
    expect_identical(drawn_on(tip_style("contrast", theme = inset_base())), alone)
  })

  it("is drawn on a tag whose page has no shadow, and a tag's none takes the page's away", {
    expect_identical(
      drawn_on(inset_base(), page_style = tip_theme(light = list(shadow = "none"))),
      paste0(inset_line, ", ", no_outer)
    )
    cleared <- drawn_on(
      tip_theme(base = tip_base(inset_shadow = "none")),
      page_style = inset_base(shadow = "0 0 0 3px rgba(255, 0, 0, 0.5)")
    )
    expect_no_match(cleared, "118", fixed = TRUE)
    expect_match(cleared, "rgba(255, 0, 0, 0.5) 0px 0px 0px 3px", fixed = TRUE)
  })

  it("reaches the tip of a table row, in light and dark", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(t = "Title"), rownames = FALSE, options = list(dom = "t")),
      rows = tip_spec("{{ t }}", style = inset_base(shadow = "none")),
      id = "insets"
    )
    page <- local_page(page_file(use_hovercraft(), table), environment())
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    for (mode in c("light", "dark")) {
      page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
      page$mouse(1, 1)
      expect_true(bench_close_tips(page))
      page$hover("table.dataTable tbody tr:nth-child(1) td:nth-child(1)")
      expect_identical(shadow_drawn(page), paste0(inset_line, ", ", no_outer), label = mode)
    }
  })
})

# Words in backticks (#503): the tip's own colours, whatever the page says about `code`.
describe("inline code in a tip (#503)", {
  # The colours of the open hint's inline code, of the words beside it and of the tip.
  code_look <- function(page, selector) {
    page$hover(selector)
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const box = document.querySelector('.%1$s:not([hidden])'); const code = box.querySelector('code');",
        " const s = getComputedStyle(code); return JSON.stringify({ code: s.color, behind: s.backgroundColor,",
        " font: s.fontFamily, words: getComputedStyle(code.parentElement).color,",
        " tip: getComputedStyle(box).backgroundColor }); })()"
      ),
      engine_names()$css
    )))
  }
  words <- "Run `summary(x)` first"

  it("is as readable as the words beside it on Bootstrap's darkly with the modern preset", {
    skip_if_not_installed("bslib")
    page <- local_page(
      page_file(
        bslib::bs_theme_dependencies(bslib::bs_theme(version = 5, preset = "darkly")),
        use_hovercraft(style = "modern"),
        tip_on(htmltools::tags$button(id = "go", type = "button", "Hover me"), words)
      ),
      environment()
    )
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    got <- code_look(page, "#go")
    expect_identical(got$code, got$words)
    expect_false(identical(got$code, got$tip))
  })

  it("keeps the tip's colours on a page whose own code colour is the tip's fill, in light and dark", {
    presets <- preset_names()
    fills <- lapply(c(light = "light", dark = "dark"), function(mode) {
      vapply(presets, function(name) preset_file(name)[[mode]]$bg, "")
    })
    # The page paints every `code` in the fill of the tip that holds it, words and background.
    page_css <- unlist(lapply(names(fills), function(mode) {
      sprintf(
        "[data-bs-theme='%s'] [%s='%s'] code { color: %s; background-color: %s; }",
        mode,
        engine_attribute("preset"),
        presets,
        fills[[mode]],
        fills[[mode]]
      )
    }))
    page <- local_page(
      page_file(
        htmltools::tags$style(htmltools::HTML(paste(c("code { color: #ff00ff; }", page_css), collapse = "\n"))),
        use_hovercraft(),
        Map(
          function(name, top) {
            place(tip_on(htmltools::tags$button(id = name, name), words, style = name), sprintf("top: %dpx", top))
          },
          presets,
          # The presets share the window's 700 px, however many there are.
          seq(20L, by = 600L %/% length(presets), length.out = length(presets))
        ),
        place(
          tip_on(
            htmltools::tags$button(id = "themed", "themed"),
            words,
            style = tip_theme(
              code = tip_box(fill = "#0f766e", colour = "#ffffff", font = tip_font(family = "Menlo, monospace"))
            )
          ),
          "top: 60px; left: 500px"
        )
      ),
      environment()
    )
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    for (mode in names(fills)) {
      page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
      for (name in presets) {
        page$mouse(1, 1)
        expect_true(bench_close_tips(page))
        got <- code_look(page, paste0("#", name))
        ink <- preset_file(name)$blocks$code[[mode]]$ink
        expect_identical(got$code, if (is.null(ink)) got$words else rgb_of(ink), label = paste(name, mode))
        expect_identical(got$tip, rgb_of(fills[[mode]][[name]]))
      }
    }
    # A theme's `code` block reaches it.
    themed <- code_look(page, "#themed")
    expect_identical(c(themed$code, themed$behind), c("rgb(255, 255, 255)", rgb_of("#0f766e")))
    expect_match(themed$font, "Menlo", fixed = TRUE)
    expect_identical(page$problems(), character())
  })
})
