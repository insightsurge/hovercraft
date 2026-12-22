skip_if_no_browser()

join_item <- function(id, top, style, wide = FALSE, left = 300L) {
  place(
    tip_on(
      htmltools::tags$button(id = id, style = if (wide) "width: 400px;", id),
      "Words about this item.",
      style = style
    ),
    sprintf("top: %dpx; left: %dpx;", top, left)
  )
}

describe("tip_join() in a real tip", {
  css <- engine_names()$css
  # The page asks for a 10 px arrow, and every tag changes one part of the join.
  path <- page_file(
    use_hovercraft(style = tip_style(join = tip_join("arrow", size = 10))),
    join_item("page", 40L, NULL),
    join_item("small", 110L, tip_join("arrow", size = 8)),
    join_item("large", 180L, tip_join("arrow", size = 12)),
    join_item("line", 250L, tip_join("line", size = 4)),
    join_item("leader", 320L, tip_join("leader", size = 4)),
    join_item("curve", 390L, tip_join("curve", size = 2.5)),
    join_item("start", 460L, tip_join("line", anchor = "start"), wide = TRUE),
    join_item("center", 530L, tip_join("line", anchor = "center"), wide = TRUE),
    join_item("end", 600L, tip_join("line", anchor = "end"), wide = TRUE),
    join_item("plain", 660L, tip_join("line")),
    join_item("auto", 250L, tip_join("line", anchor = "auto"), wide = TRUE, left = 470L),
    join_item("none", 40L, tip_join("none"), left = 620L),
    join_item(
      "night",
      110L,
      tip_style(
        join = tip_join("line", size = 3),
        theme = tip_theme(light = list(border = "#475569"), dark = list(border = "#f0abfc"))
      ),
      left = 620L
    ),
    join_item(
      "coloured",
      180L,
      tip_join("line", size = 3, colour = c(light = "#1D4ED8", dark = "#93C5FD")),
      left = 620L
    )
  )
  page <- local_page(path, environment())

  # What the open tip draws for item `id`: the arrow's side, the stroke and the join's first point, as the engine drew
  # them.
  drawn <- function(id) {
    page$hover(paste0("#", id))
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const box = document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])');",
        " const svg = document.querySelector('.%1$s-join'); const path = svg?.querySelector('path');",
        " const item = document.getElementById('%2$s').getBoundingClientRect();",
        " const after = getComputedStyle(box, '::after');",
        # Where the line between the centres of the item and of the tip leaves the item: the engine joins an item whose
        # anchor is "center" there, not at the middle of the item.
        " const tip = box.getBoundingClientRect(); const dx = tip.left + tip.width / 2 - (item.left + item.width / 2);",
        " const dy = tip.top + tip.height / 2 - (item.top + item.height / 2);",
        " const along = Math.min(dx ? item.width / 2 / Math.abs(dx) : Infinity, dy ? item.height / 2 / Math.abs(dy) : Infinity);",
        " const toward = item.width / 2 + dx * along;",
        " const point = path ? path.getAttribute('d').match(/^M([0-9.]+),([0-9.]+)/).slice(1).map(Number) : null;",
        " return JSON.stringify({ arrow: after.width, arrows: after.content !== 'none',",
        " stroke: svg ? svg.style.getPropertyValue('--%3$s-i-tip-join-width') : null,",
        " colour: svg ? svg.style.getPropertyValue('--%3$s-i-tip-join-line') : null,",
        " dot: svg?.querySelector('circle')?.getAttribute('r') ?? null,",
        " start: point ? point[0] - item.left : null, width: item.width, toward: toward }); })()"
      ),
      css,
      id,
      engine_names()$prefix
    )))
  }

  it("draws the page's arrow size, and a tag's own over it", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    expect_identical(drawn("page")$arrow, "10px")
    expect_identical(drawn("small")$arrow, "8px")
    expect_identical(drawn("large")$arrow, "12px")
  })

  it("draws a line, a leader and a curve at the stroke asked for", {
    expect_identical(drawn("line")$stroke, "4")
    got <- drawn("leader")
    expect_identical(got$stroke, "4")
    # A leader's dot grows with the stroke.
    expect_gt(as.numeric(got$dot), 3)
    expect_identical(drawn("curve")$stroke, "2.5")
  })

  it("leaves the stroke to the engine's own size when the tag gives none, and ignores the page's arrow size", {
    expect_identical(drawn("plain")$stroke, "1.25")
    expect_identical(page$problems(), character())
  })

  it("lands the join at the start, the centre or the end of a wide item", {
    start <- drawn("start")
    center <- drawn("center")
    end <- drawn("end")
    expect_lt(start$start, 20)
    # In pixels: an item's "center" joins where the line between the centres of the item and the tip leaves the item,
    # which is not the item's middle when the tip sits to one side; within a pixel of rounding.
    expect_lte(abs(center$start - center$toward), 1)
    expect_gt(end$start, end$width - 20)
  })

  it("lands an auto join where the pointer entered the item", {
    page$hover("#plain")
    box <- jsonlite::fromJSON(page$evaluate(
      "JSON.stringify(document.getElementById('auto').getBoundingClientRect().toJSON())"
    ))
    # In from the right end of the item, so the centre and the start are both far from it.
    x <- box$left + box$width - 30
    page$mouse(box$right + 5, box$top + box$height / 2)
    page$mouse(x, box$top + box$height / 2)
    expect_true(page$wait_until(sprintf(
      paste0(
        "(() => { const p = document.querySelector('.%s-join path'); const m = p?.getAttribute('d').match(/^M([0-9.]+)/);",
        " return !!m && Math.abs(Number(m[1]) - %f) < 6; })()"
      ),
      engine_names()$css,
      x
    )))
  })

  it("draws no join of any kind for none", {
    got <- drawn("none")
    expect_null(got$stroke)
    expect_false(got$arrows)
  })

  it("draws the join colour in light and dark mode", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'light'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'light'"))
    expect_identical(tolower(drawn("coloured")$colour), "#1d4ed8")
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    expect_identical(tolower(drawn("coloured")$colour), "#93c5fd")
  })

  it("keeps the size in dark mode, and strokes the line in the theme's dark border", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    got <- drawn("night")
    expect_identical(got$stroke, "3")
    expect_identical(got$colour, "#f0abfc")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a preset the page gives over the option's join", {
  # The option asks for a 10 px arrow that lands where the pointer enters; the page's lively draws its own curve.
  path <- withr::with_options(
    list(hovercraft.style = tip_join("arrow", size = 10, anchor = "auto")),
    page_file(use_hovercraft(style = "lively"), join_item("lively", 80L, NULL), .env = environment())
  )
  page <- local_page(path, environment())

  it("draws the preset's curve at its own size, not the option's arrow", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    page$hover("#lively")
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%1$s-join')?.style.getPropertyValue('--%2$s-i-tip-join-width') === '1.25'",
      engine_names()$css,
      engine_names()$prefix
    )))
    expect_identical(page$problems(), character())
  })
})
