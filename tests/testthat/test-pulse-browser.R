skip_if_no_browser()

describe("pulse = TRUE", {
  item <- function(id, top, ...) {
    place(
      tip_on(htmltools::tags$button(id = id, id), "Words about this item.", id = paste0(id, "_tip"), ...),
      sprintf("top: %dpx; left: 300px;", top)
    )
  }
  path <- page_file(
    use_hovercraft(),
    item("a", 60L, pulse = TRUE),
    item("b", 140L, pulse = TRUE),
    item("c", 220L, pulse = TRUE),
    item("quiet", 300L)
  )
  page <- local_page(path, environment())
  glowing <- function(id) {
    page$evaluate(sprintf(
      "(() => { const s = getComputedStyle(document.getElementById('%s')); return s.animationName !== 'none' && s.animationDuration !== '0s'; })()",
      id
    ))
  }

  it("glows the marked items, staggered, and leaves the others", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", tip_names()$global)))
    expect_true(page$wait_until("document.getElementById('a').getAnimations().length > 0"))
    expect_true(glowing("a"))
    expect_false(glowing("quiet"))
    delays <- jsonlite::fromJSON(page$evaluate(
      "JSON.stringify(['a', 'b', 'c'].map((id) => getComputedStyle(document.getElementById(id)).animationDelay))"
    ))
    expect_equal(length(unique(delays)), 3L)
  })

  it("stops an item's glow when the pointer comes to it, and not the others'", {
    page$hover("#a")
    expect_true(page$wait_until("document.getElementById('a').getAnimations().length === 0"))
    expect_true(glowing("b"))
  })

  it("stops on keyboard focus too", {
    page$evaluate("document.getElementById('b').focus(); 0")
    expect_true(page$wait_until("document.getElementById('b').getAnimations().length === 0"))
  })

  it("stays stopped if the item is drawn again with the same tip id, in the same visit", {
    page$evaluate(
      "const a = document.getElementById('a'); a.setAttribute(a.getAttributeNames().find((n) => n.endsWith('-pulse')), 'true'); 0"
    )
    page$settle()
    expect_equal(page$evaluate("document.getElementById('a').getAnimations().length"), 0)
  })

  it("holds a still glow under reduced motion", {
    page$emulate("prefers-reduced-motion", "reduce")
    got <- page$evaluate(
      "(() => { const s = getComputedStyle(document.getElementById('c')); return s.animationName + '|' + (s.boxShadow !== 'none'); })()"
    )
    expect_identical(got, "none|true")
    page$emulate("prefers-reduced-motion", "no-preference")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})
