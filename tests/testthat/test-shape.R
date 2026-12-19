tag_html <- function(style) as.character(tip_on(htmltools::tags$button("Run"), "Words", style = style))
variable <- function(name) paste0("--", sub("^data-", "", tip_names()$attribute), "-", name)

describe("tip_style(shape =)", {
  it("takes every shape the engine's contract lists, and leaves it to be inherited", {
    expect_setequal(tip_shape_names(), c("card", "cut", "pill", "block", "edge"))
    for (shape in tip_shape_names()) {
      expect_identical(tip_style(shape = shape)$shape, shape)
    }
    expect_null(tip_style()$shape)
  })

  it("refuses a shape the engine does not draw, with the choices", {
    expect_error(tip_style(shape = "attached"), "pill", class = "hovercraft_error_style_shape")
    expect_error(tip_style(shape = "pil"), "Did you mean", class = "hovercraft_error_style_shape")
    expect_error(tip_style(shape = 1), class = "hovercraft_error_argument")
    expect_error(tip_style(shape = c("cut", "pill")), class = "hovercraft_error_argument")
  })

  it("writes the shape as the engine's variable, on the page and on a tag", {
    expect_match(tip_size_css(tip_style(shape = "edge"), "body"), paste0(variable("shape"), ": edge;"), fixed = TRUE)
    tag <- tip_style_tag(tip_style(shape = "pill"))
    expect_false(is.null(tag$attribs[[tip_theme_attribute()]]))
    expect_match(tag_html(tip_style(shape = "pill")), tip_theme_attribute(), fixed = TRUE)
    # Two tags with two shapes get two markers.
    expect_false(identical(
      tip_style_tag(tip_style(shape = "pill"))$attribs[[tip_theme_attribute()]],
      tip_style_tag(tip_style(shape = "cut"))$attribs[[tip_theme_attribute()]]
    ))
    expect_identical(tip_size_css(tip_style(), "body"), "")
  })

  it("keeps a preset beside it", {
    style <- tip_style("modern", shape = "pill")
    expect_identical(c(style$preset, style$shape), c("modern", "pill"))
  })

  it("merges value by value, the nearer winning", {
    far <- tip_style(shape = "block", gap = 8)
    expect_identical(tip_style_over(tip_style(gap = 4), far)$shape, "block")
    expect_identical(tip_style_over(tip_style(shape = "cut"), far)$shape, "cut")
    expect_identical(tip_style_over(tip_style(shape = "cut"), far)$gap, 8L)
  })

  it("prints the shape", {
    expect_identical(format(tip_style("sober", shape = "cut")), "tip_style(\"sober\", shape = \"cut\")")
  })
})
