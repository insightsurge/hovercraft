skip_if_no_browser()

join_item <- function(id, top, style, wide = FALSE) {
  place(
    tip_on(
      htmltools::tags$button(id = id, style = if (wide) "width: 400px;", id),
      "Words about this item.",
      style = style
    ),
    sprintf("top: %dpx; left: 300px;", top)
  )
}

describe("tip_join() in a real tip", {
  css <- tip_names()$css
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
    join_item("plain", 660L, tip_join("line"))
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
        " const point = path ? path.getAttribute('d').match(/^M([0-9.]+),([0-9.]+)/).slice(1).map(Number) : null;",
        " return JSON.stringify({ arrow: after.width, stroke: svg ? svg.style.getPropertyValue('--%1$s-join-width') : null,",
        " dot: svg?.querySelector('circle')?.getAttribute('r') ?? null,",
        " start: point ? point[0] - item.left : null, width: item.width }); })()"
      ),
      css,
      id
    )))
  }

  it("draws the page's arrow size, and a tag's own over it", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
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
    expect_equal(center$start, center$width / 2, tolerance = 1)
    expect_gt(end$start, end$width - 20)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})
