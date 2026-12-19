tag_html <- function(style) as.character(tip_on(htmltools::tags$button("Run"), "Words", style = style))
# The CSS and the ops that dependencies carry for the page, decoded.
ops_of <- function(deps) {
  unlist(
    lapply(Filter(function(dep) !is.null(dep$meta[["hovercraft-ops"]]), deps), function(dep) {
      jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hovercraft-ops"]])), simplifyVector = FALSE)
    }),
    recursive = FALSE
  )
}
css_of <- function(deps) {
  paste(vapply(Filter(function(op) identical(op$op, "css"), ops_of(deps)), function(op) op$text, ""), collapse = "\n")
}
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
    expect_error(tip_style(shape = NA_character_), class = "hovercraft_error_argument")
    expect_error(tip_style(shape = ""), class = "hovercraft_error_argument")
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

describe("shape = wherever style = goes", {
  it("reaches a table and a target, the target's own shape winning", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      style = tip_style(shape = "block", gap = 8),
      cells = list(b = tip_spec("{{ b }}", style = tip_style(shape = "edge")))
    )
    css <- css_of(htmltools::findDependencies(table))
    expect_match(css, paste0(variable("shape"), ": edge;"), fixed = TRUE)
    expect_match(css, paste0(variable("gap"), ": 8px;"), fixed = TRUE)
  })

  it("is written by options(hovercraft.style = ) for every page", {
    withr::local_options(hovercraft.style = tip_style(shape = "block"))
    expect_match(css_of(use_hovercraft()), paste0(variable("shape"), ": block;"), fixed = TRUE)
  })

  it("gives way to a preset the page gives, unless the page gives a shape too", {
    withr::local_options(hovercraft.style = tip_style(shape = "block"))
    own <- function(deps) Filter(function(dep) identical(dep$name, "hovercraft-style"), deps)
    expect_match(css_of(own(use_hovercraft(style = "lively"))), paste0(variable("shape"), ": initial;"), fixed = TRUE)
    expect_match(
      css_of(own(use_hovercraft(style = tip_style("lively", shape = "pill")))),
      paste0(variable("shape"), ": pill;"),
      fixed = TRUE
    )
  })
})
