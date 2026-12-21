skip_if_no_browser()

shape_item <- function(id, top, style, left = 300L) {
  place(
    tip_on(htmltools::tags$button(id = id, id), "Words about this item.", style = style),
    sprintf("top: %dpx; left: %dpx;", top, left)
  )
}

# What the open hint draws: the engine's shape mark, the corner it cut, the box's border, corner and shadow, and whether
# an arrow or a join line is drawn.
shape_drawn <- function(page, id) {
  page$hover(paste0("#", id))
  jsonlite::fromJSON(page$evaluate(sprintf(
    paste0(
      "(() => { const box = document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])');",
      " const cs = getComputedStyle(box); const corners = { tl: 'top-left', tr: 'top-right', bl: 'bottom-left',",
      " br: 'bottom-right' }; const cut = corners[box.dataset.cut] ?? null;",
      " return JSON.stringify({ shape: box.dataset.shape ?? 'card', cut: cut,",
      " bevel: CSS.supports('corner-shape: bevel'), cut_shape: cut ? cs.getPropertyValue('corner-' + cut + '-shape') : null,",
      " cut_radius: cut ? parseFloat(cs.getPropertyValue('border-' + cut + '-radius')) : null,",
      " radius: parseFloat(cs.borderBottomRightRadius), top: parseFloat(cs.borderTopWidth),",
      " start: parseFloat(cs.borderLeftWidth), start_colour: cs.borderLeftColor, shadow: cs.boxShadow,",
      " shape_size: getComputedStyle(document.getElementById('%2$s')).getPropertyValue('--hc-tip-shape-size').trim(),",
      " box_size: cs.getPropertyValue('--hc-i-tip-shape-size').trim(),",
      " shape_colour: cs.getPropertyValue('--hc-tip-shape-colour').trim(),",
      " arrow: box.hasAttribute('data-arrow'), join: !!document.querySelector('.%1$s-join') }); })()"
    ),
    tip_names()$css,
    id
  )))
}

describe("tip_style(shape =) in a real tip", {
  shapes <- tip_shape_names()
  # The page draws an offset shape, in a theme whose border and accent are known in light and dark; each tag draws one
  # shape, and the last two edit a preset.
  theme <- tip_theme(
    base = tip_base(accent = c("#7e22ce", dark = "#f0abfc")),
    light = list(border = "#475569"),
    dark = list(border = "#f0abfc")
  )
  path <- page_file(
    use_hovercraft(style = tip_style(shape = "offset", theme = theme)),
    shape_item("page", 40L, NULL),
    !!!lapply(seq_along(shapes), function(i) shape_item(shapes[[i]], 40L + 60L * i, tip_style(shape = shapes[[i]]))),
    shape_item("preset", 400L, tip_style("modern", shape = "pill")),
    shape_item("modern", 460L, "modern")
  )
  page <- local_page(path, environment())
  drawn <- function(id) shape_drawn(page, id)

  it("draws the page's offset shape where a tag gives none: a 2 px edge and a hard shadow in the border's colour", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    got <- drawn("page")
    expect_identical(got$shape, "block")
    expect_equal(got$top, 2)
    expect_match(got$shadow, "rgb(71, 85, 105) 4px 4px 0px", fixed = TRUE)
  })

  it("draws each shape a tag asks for, over the page's", {
    for (shape in shapes) {
      expect_identical(drawn(shape)$shape, tip_shape_engine_name(shape), info = shape)
    }
  })

  it("cuts the corner nearest the item, or rounds it more where the browser cannot cut", {
    got <- drawn("cut")
    expect_false(is.null(got$cut))
    if (got$bevel) {
      # Chrome gives a bevel's computed value as the superellipse it is.
      expect_true(got$cut_shape %in% c("bevel", "superellipse(0)"), info = got$cut_shape)
    } else {
      expect_gte(got$cut_radius, 12)
    }
  })

  it("rounds a pill's ends past the card's corner", {
    expect_gt(drawn("pill")$radius, drawn("card")$radius)
  })

  it("draws the edge as a 4 px accent bar on the start edge, with no arrow and no join line", {
    got <- drawn("edge")
    expect_equal(got$start, 4)
    expect_identical(got$start_colour, "rgb(126, 34, 206)")
    expect_false(got$arrow)
    expect_false(got$join)
  })

  it("edits a preset: modern with a pill draws the pill, and modern alone its own card", {
    # A preset on the tag is nearer than the page's setting, so it wins: modern carries no shape, so a card.
    expect_identical(drawn("modern")$shape, "card")
    got <- drawn("preset")
    expect_identical(got$shape, "pill")
    expect_gt(got$radius, drawn("modern")$radius)
  })

  it("keeps each shape in dark mode, in the theme's dark colours", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    expect_match(drawn("offset")$shadow, "rgb(240, 171, 252) 4px 4px 0px", fixed = TRUE)
    expect_identical(drawn("edge")$start_colour, "rgb(240, 171, 252)")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("tip_shape() intensity and colour in a real tip", {
  sized <- tip_shape_sized_names()
  levels <- c(-1, 0, 1)
  cases <- expand.grid(shape = sized, intensity = levels, stringsAsFactors = FALSE)
  items <- lapply(seq_len(nrow(cases)), function(i) {
    id <- sprintf("s-%s-%s", cases$shape[[i]], sub("-", "m", as.character(cases$intensity[[i]])))
    shape_item(
      id,
      40L + 50L * (i - 1L),
      tip_style(shape = tip_shape(cases$shape[[i]], intensity = cases$intensity[[i]]))
    )
  })
  path <- page_file(
    use_hovercraft(),
    !!!items,
    # The colour items sit in a second column: the first column fills the 700 px viewport.
    shape_item(
      "offset-col",
      40L,
      tip_style("swiss", shape = tip_shape("offset", colour = c(light = "#1D4ED8", dark = "#93C5FD"))),
      left = 600L
    ),
    shape_item(
      "edge-col",
      120L,
      tip_style("sober", shape = tip_shape("edge", colour = c(light = "#B45309", dark = "#FBBF24"))),
      left = 600L
    )
  )
  page <- local_page(path, environment())
  drawn <- function(id) shape_drawn(page, id)

  it("draws every sized shape at intensity -1, 0 and 1 matching the contract range", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    for (i in seq_len(nrow(cases))) {
      shape <- cases$shape[[i]]
      intensity <- cases$intensity[[i]]
      px <- tip_shape_size_px(shape, intensity)
      id <- sprintf("s-%s-%s", shape, sub("-", "m", as.character(intensity)))
      got <- drawn(id)
      expect_identical(got$shape, tip_shape_engine_name(shape), info = id)
      expect_identical(got$shape_size, paste0(tip_number_css(px), "px"), info = id)
      expect_identical(got$box_size, paste0(tip_number_css(px), "px"), info = id)
      if (identical(shape, "offset")) {
        expect_match(got$shadow, sprintf("%dpx %dpx 0px", px, px), fixed = TRUE, info = id)
      } else if (identical(shape, "edge")) {
        expect_equal(got$start, px, info = id)
      } else if (identical(shape, "cut")) {
        expect_equal(got$cut_radius, px, info = id)
      }
    }
  })

  it("draws the shape colour in light and dark mode", {
    expect_match(drawn("offset-col")$shadow, "rgb(29, 78, 216)", fixed = TRUE)
    expect_identical(drawn("edge-col")$start_colour, "rgb(180, 83, 9)")
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    expect_match(drawn("offset-col")$shadow, "rgb(147, 197, 253)", fixed = TRUE)
    expect_identical(drawn("edge-col")$start_colour, "rgb(251, 191, 36)")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a preset the page gives over the option's shape", {
  path <- withr::with_options(
    list(hovercraft.style = tip_style(shape = "offset")),
    page_file(use_hovercraft(style = "lively"), shape_item("lively", 80L, NULL), .env = environment())
  )
  page <- local_page(path, environment())

  it("draws the preset's card, not the option's offset shape", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_identical(shape_drawn(page, "lively")$shape, "card")
    expect_identical(page$problems(), character())
  })
})
