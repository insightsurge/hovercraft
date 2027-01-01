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

# Every setting of a look, from R to the drawn tip. A plain test walks the engine's contract and checks that R has a
# route for each key (test-engine.R, "the engine's looks, from R"); this checks that each route draws something. How the
# engine draws a look, and which of two nested looks wins in it, is tested in the engine's own source.
#
# All tags stand on one page and a script opens them one after the other through the engine's own door, with no pointer:
# one row here costs milliseconds. A row is the style of its tag, what is read, and what the page must say.
#
# What a row can read from the tip on show (`box`), its tag (`item`) and the animations it entered with (`moves`).
look_readers <- "{
  css: (box, prop) => getComputedStyle(box)[prop],
  after: (box, prop) => getComputedStyle(box, '::after')[prop],
  title: (box, prop) => getComputedStyle(box.querySelector('.hc-tip-title'))[prop],
  handle: (box, prop) => getComputedStyle(box.querySelector('.hc-tip-handle'))[prop],
  buttons: (box, prop) => getComputedStyle(box.querySelector('.hc-tip-buttons'))[prop],
  shape: (box) => box.dataset.shape ?? 'card',
  cut: (box) => 'cut' in box.dataset,
  classed: (box, name) => box.classList.contains(name),
  has: (box, selector) => box.querySelector(selector) !== null,
  width: (box) => Math.round(box.getBoundingClientRect().width),
  gap: (box, _, item) => Math.round(box.getBoundingClientRect().top - item.getBoundingClientRect().bottom),
  side: (box) => box.dataset.side,
  join: () => document.querySelector('.hc-tip-join')?.dataset.join ?? 'none',
  join_width: () => document.querySelector('.hc-tip-join')?.style.getPropertyValue('--hc-i-tip-join-width').trim(),
  join_colour: () => document.querySelector('.hc-tip-join')?.style.getPropertyValue('--hc-i-tip-join-line').trim(),
  moves: (box, word, item, moves) => word ? moves.join(' ').includes(word) : moves.length,
}"

look_row <- function(style, read, want, prop = "", ...) {
  list(style = style, read = read, prop = prop, want = want, args = list(...))
}

# The page of some rows; `looks_drawn()` opens each and gives what was read, by the row's name.
looks_page <- function(rows, style = NULL, env = parent.frame()) {
  words <- paste(rep("Revenue is the gross amount billed in the period.", 12), collapse = " ")
  tags <- Map(
    function(row, name) {
      args <- list(
        tag = htmltools::tags$button(id = name, name),
        template = tip_template(tip_title("Title"), tip_text(words)),
        record = list(a = 1),
        placement = "bottom",
        style = row$style,
        pin = TRUE,
        id = paste0(name, "_tip")
      )
      args[names(row$args)] <- row$args
      place(suppressWarnings(do.call(tip_on, args)), "top: 60px; left: 400px;")
    },
    rows,
    names(rows)
  )
  local_page(page_file(use_hovercraft(style = style), !!!unname(tags)), env)
}

looks_drawn <- function(page, rows) {
  specs <- unname(Map(function(row, name) list(id = name, read = row$read, prop = row$prop), rows, names(rows)))
  page$evaluate(sprintf(
    "window.__looks = null; (async () => {
      const readers = %s; const out = {}; const moves = [];
      const open = () => document.querySelector('.%2$s:not(.%2$s-pin):not([hidden])');
      const until = async (test) => { while (!test()) await new Promise((next) => setTimeout(next, 20)); };
      const animate = Element.prototype.animate;
      Element.prototype.animate = function (frames, options) {
        moves.push(JSON.stringify(frames)); return animate.call(this, frames, options);
      };
      for (const { id, read, prop } of %3$s) {
        const item = document.getElementById(id); moves.length = 0;
        await until(() => window.Hovercraft?.show(item));
        await until(() => open() && item.getAttribute('%4$s') === 'hint' && !document.querySelector('[data-join-drawing]'));
        await until(() => open().getAnimations().every((a) => a.playState !== 'running'));
        out[id] = readers[read](open(), prop, item, moves);
        window.Hovercraft.hide(); await until(() => !open());
      }
      Element.prototype.animate = animate; window.__looks = JSON.stringify(out);
    })(); 0",
    look_readers,
    engine_names()$css,
    jsonlite::toJSON(specs, auto_unbox = TRUE),
    engine_attribute("open")
  ))
  page$wait_until("window.__looks !== null")
  jsonlite::fromJSON(page$evaluate("window.__looks"))
}

expect_looks <- function(page, rows) {
  got <- looks_drawn(page, rows)
  for (name in names(rows)) {
    expect_identical(got[[name]], rows[[name]]$want, label = paste("what", name, "draws"))
  }
}

base_of <- function(...) tip_theme(base = tip_base(...))
svg_icon <- htmltools::tags$svg(class = "own-icon", viewBox = "0 0 8 8")

describe("every setting of a style on the drawn tip", {
  rows <- list(
    fill = look_row(base_of(fill = "#1b3a6b", colour = "#ffffff"), "css", "rgb(27, 58, 107)", "backgroundColor"),
    words = look_row(base_of(fill = "#1b3a6b", colour = "#fefefe"), "css", "rgb(254, 254, 254)", "color"),
    border = look_row(base_of(border = "#475569"), "css", "rgb(71, 85, 105)", "borderTopColor"),
    border_width = look_row(base_of(border_width = 4), "css", "4px", "borderTopWidth"),
    padding = look_row(base_of(padding = 5), "css", "5px", "padding"),
    padding_x = look_row(base_of(padding = 5, padding_x = 30), "css", "5px 30px", "padding"),
    radius = look_row(base_of(radius = 7), "css", "7px", "borderBottomRightRadius"),
    family = look_row(base_of(family = "serif"), "css", "serif", "fontFamily"),
    size = look_row(base_of(size = 19), "css", "19px", "fontSize"),
    shadow = look_row(base_of(shadow = "none"), "css", "rgba(0, 0, 0, 0) 0px 0px 0px 0px", "boxShadow"),
    inset_shadow = look_row(
      base_of(shadow = "none", inset_shadow = "inset 0 0 0 1px #0f766e"),
      "css",
      "rgb(15, 118, 110) 0px 0px 0px 1px inset, rgba(0, 0, 0, 0) 0px 0px 0px 0px",
      "boxShadow"
    ),
    title = look_row(tip_theme(title = tip_font(colour = "#7c2d12")), "title", "rgb(124, 45, 18)", "color"),
    preset = look_row("sober", "css", "2px", "borderBottomRightRadius"),
    class = look_row(tip_style(class = "mine"), "classed", TRUE, "mine"),
    max_width = look_row(tip_style(max_width = 200), "width", 200L),
    gap = look_row(tip_style(gap = 24, join = "none"), "gap", 24L),
    side = look_row(NULL, "side", "right", placement = "right"),
    line = look_row(tip_join("line", size = 4), "join", "line"),
    leader = look_row(tip_join("leader"), "join", "leader"),
    curve = look_row(tip_join("curve"), "join", "curve"),
    no_join = look_row(tip_join("none"), "join", "none"),
    join_size = look_row(tip_join("line", size = 4), "join_width", "4"),
    join_colour = look_row(tip_join("line", colour = "#1D4ED8"), "join_colour", "#1d4ed8"),
    pill = look_row(tip_style(shape = "pill"), "shape", "pill"),
    offset = look_row(tip_style(shape = "offset"), "shape", "block"),
    edge = look_row(tip_style(shape = "edge"), "shape", "edge"),
    cut = look_row(tip_style(shape = "cut"), "cut", TRUE),
    still = look_row(tip_style(motion = "none", join = "none"), "moves", 0L),
    fade = look_row(tip_style(motion = "fade", join = "none"), "moves", TRUE, "opacity"),
    slide = look_row(tip_style(motion = "slide", join = "none"), "moves", TRUE, "translateY(-4px)"),
    pop = look_row(tip_motion(enter = "pop"), "moves", TRUE, "scale("),
    toolbar_offset = look_row(tip_toolbar(offset = -6), "buttons", "-6px", "insetBlockStart"),
    toolbar_round = look_row(tip_toolbar(rounded = TRUE), "handle", "50%", "borderTopLeftRadius"),
    toolbar_icon = look_row(tip_toolbar(icons = list(pin = svg_icon)), "has", TRUE, ".hc-tip-handle .own-icon"),
    title_icon = look_row(
      NULL,
      "has",
      TRUE,
      "svg.hc-tip-title-icon.own-icon",
      template = tip_template(tip_title("Title", icon = svg_icon))
    ),
    no_title_icon = look_row(
      "terminal",
      "has",
      FALSE,
      ".hc-tip-title-icon",
      template = tip_template(tip_title("Title", icon = FALSE))
    )
  )
  page <- looks_page(rows, env = environment())

  it("reaches the tip of its tag", {
    expect_looks(page, rows)
  })
})

describe("looks given at more than one place", {
  navy <- tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff"), dark = list(bg = "#9ec5fe", text = "#0b1f3a"))
  rows <- list(
    page_fill = look_row(NULL, "css", "rgb(27, 58, 107)", "backgroundColor"),
    page_corner = look_row(NULL, "css", "2px", "borderBottomRightRadius"),
    page_class = look_row(NULL, "classed", TRUE, "wide"),
    own_fill = look_row(base_of(fill = "#7a1f1f", colour = "#ffffff"), "css", "rgb(122, 31, 31)", "backgroundColor"),
    own_fill_page_corner = look_row(
      base_of(fill = "#7a1f1f", colour = "#ffffff"),
      "css",
      "2px",
      "borderBottomRightRadius"
    ),
    own_gap = look_row(tip_style(gap = 2), "gap", 2L),
    own_gap_page_width = look_row(tip_style(gap = 2), "width", 220L),
    own_class = look_row(tip_style(class = "own"), "classed", FALSE, "wide"),
    # A value equal to the page's still beats the tag's own preset (#404).
    own_value_over_own_preset = look_row(tip_style("hud", gap = 20, join = "none"), "gap", 20L)
  )
  style <- tip_style("sober", theme = navy, class = "wide", gap = 20, max_width = 220, join = "none")

  it("come from the page's call, and a tag's own wins value by value", {
    page <- looks_page(rows, style = style, env = environment())
    expect_looks(page, rows)
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    dark <- rows["page_fill"]
    dark$page_fill$want <- "rgb(158, 197, 254)"
    expect_looks(page, dark)
  })

  it("come from options(hovercraft.style =), under what the page's call gives, in dark mode too", {
    withr::local_options(hovercraft.style = tip_style("sober", theme = navy))
    maroon <- tip_theme(light = list(bg = "#7a1f1f", text = "#ffffff"))
    page <- looks_page(rows[c("page_fill", "page_corner")], style = maroon, env = environment())
    want <- rows[c("page_fill", "page_corner")]
    want$page_fill$want <- "rgb(122, 31, 31)"
    expect_looks(page, want)
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_looks(page, want)
  })
})

describe("a style given to a table", {
  skip_if_not_installed("DT")
  table <- tip_table(
    DT::datatable(data.frame(team = "Owls", wins = 7), rownames = FALSE, options = list(dom = "t")),
    cells = list(
      team = tip_spec("{{ team }}"),
      wins = tip_spec("{{ wins }}", style = tip_style(class = "column", join = "none"))
    ),
    style = tip_style(class = "table", join = "leader")
  )
  page <- local_page(page_file(use_hovercraft(), table), environment())
  cell <- function(n) sprintf("table.dataTable tbody td:nth-child(%d)", n)
  drawn_by <- function(n) {
    page$hover(cell(n))
    page$evaluate(
      "(() => { const b = document.querySelector('.hc-tip:not([hidden])'); return [b.classList.contains('table'), b.classList.contains('column'), !!document.querySelector('.hc-tip-join')].join(' '); })()"
    )
  }

  it("reaches its cells, and a column's own wins over it", {
    expect_identical(drawn_by(1), "true false true")
    expect_identical(drawn_by(2), "false true false")
  })
})
