skip_if_no_browser()

describe("tip_style(shape =) in a real tip", {
  shapes <- tip_shape_names()
  item <- function(id, top, style) {
    place(
      tip_on(htmltools::tags$button(id = id, id), "Words about this item.", style = style),
      sprintf("top: %dpx; left: 300px;", top)
    )
  }
  # The page says a block; each tag draws one shape, and the last one edits a preset.
  path <- page_file(
    use_hovercraft(style = tip_style(shape = "block")),
    item("page", 40L, NULL),
    !!!lapply(seq_along(shapes), function(i) item(shapes[[i]], 40L + 60L * i, tip_style(shape = shapes[[i]]))),
    item("preset", 400L, tip_style("modern", shape = "pill")),
    item("modern", 460L, "modern")
  )
  page <- local_page(path, environment())
  css <- tip_names()$css

  # The shape the engine drew on the open hint, `card` when it marks none, and the box's corner and edge.
  drawn <- function(id) {
    page$hover(paste0("#", id))
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const box = document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])');",
        " const cs = getComputedStyle(box);",
        " return JSON.stringify({ shape: box.dataset.shape ?? 'card', radius: parseFloat(cs.borderTopLeftRadius),",
        " start: parseFloat(cs.borderLeftWidth), top: parseFloat(cs.borderTopWidth),",
        " preset: box.closest('[%2$s]')?.getAttribute('%2$s') ?? box.getAttribute('%2$s') }); })()"
      ),
      css,
      tip_attribute("preset")
    )))
  }

  it("draws the page's shape where a tag gives none", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    got <- drawn("page")
    expect_identical(got$shape, "block")
    expect_equal(got$top, 2)
  })

  it("draws each shape a tag asks for, over the page's", {
    for (shape in shapes) {
      expect_identical(drawn(shape)$shape, shape, info = shape)
    }
    expect_gt(drawn("pill")$radius, drawn("card")$radius)
    edge <- drawn("edge")
    expect_gt(edge$start, edge$top)
  })

  it("edits a preset: modern with a pill draws the pill, and modern alone its own card", {
    # A preset on the tag is nearer than the page's setting, so it wins: modern carries no shape, so a card.
    expect_identical(drawn("modern")$shape, "card")
    got <- drawn("preset")
    expect_identical(got$shape, "pill")
    expect_gt(got$radius, drawn("modern")$radius)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})
