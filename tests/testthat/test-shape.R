tag_html <- function(style) as.character(tip_on(htmltools::tags$button("Run"), "Words", style = style))

describe("tip_shape()", {
  it("maps every engine contract shape word to R, renaming block to offset and nothing else", {
    contract_shapes <- unlist(size_field("shape")$values)
    # Written out on purpose, not read from the contract: the help page states it, so an engine copy that changes it must
    # fail here and bring the help page along.
    expect_setequal(shape_names(), c("card", "cut", "pill", "offset", "edge"))
    expect_setequal(vapply(shape_names(), shape_engine_name, ""), contract_shapes)
    for (shape in shape_names()) {
      expect_identical(tip_shape(shape)$type, shape)
      expect_identical(tip_style(shape = shape)$shape, shape)
    }
    expect_error(tip_shape("block"), "offset", class = "hc_error_style_shape")
    expect_error(tip_style(shape = "block"), "offset", class = "hc_error_style_shape")
    expect_identical(
      shape_values(tip_style(shape = "offset")),
      stats::setNames(list("block"), size_field("shape")$maps_to)
    )
  })

  it("allows any argument to be left out, including type", {
    expect_s3_class(tip_shape(), "hc_shape")
    expect_identical(unclass(tip_shape()), list())
    expect_identical(unclass(tip_shape(intensity = 0.5)), list(intensity = 0.5))
    expect_identical(unclass(tip_shape(colour = "#1D4ED8")), list(colour = c(light = "#1d4ed8")))
    expect_identical(
      unclass(tip_shape("offset", intensity = -0.5, colour = c(light = "#1D4ED8", dark = "#93C5FD"))),
      list(type = "offset", intensity = -0.5, colour = c(light = "#1d4ed8", dark = "#93c5fd"))
    )
  })

  it("maps intensity piecewise straight onto each shape's contract range", {
    ranges <- size_field("shape_size")$by_shape
    for (engine_word in names(ranges)) {
      rule <- ranges[[engine_word]]
      r_word <- shape_r_name(engine_word)
      expect_equal(shape_size_px(r_word, -1), rule$min, info = r_word)
      expect_equal(shape_size_px(r_word, 0), rule$default, info = r_word)
      expect_equal(shape_size_px(r_word, 1), rule$max, info = r_word)
      expect_equal(shape_size_px(r_word, -0.5), (rule$min + rule$default) / 2, info = r_word)
      expect_equal(shape_size_px(r_word, 0.5), (rule$default + rule$max) / 2, info = r_word)
    }
    expect_null(shape_size_px("card", 0))
  })

  it("errors on intensity outside -1 to 1 instead of clamping silently", {
    expect_error(tip_shape("cut", intensity = -1.1), "-1 to 1", class = "hc_error_style_shape")
    expect_error(tip_shape("cut", intensity = 1.01), "-1 to 1", class = "hc_error_style_shape")
    expect_error(tip_shape(intensity = 2), "-1 to 1", class = "hc_error_style_shape")
    for (bad in list("0.5", c(0, 1), NA_real_, Inf, -Inf, TRUE)) {
      expect_error(tip_shape("cut", intensity = bad), class = "hc_error_argument")
    }
  })

  it("refuses intensity on card, and allows card without intensity", {
    expect_identical(tip_shape("card")$type, "card")
    expect_error(tip_shape("card", intensity = 0.5), "card", class = "hc_error_style_shape")
    expect_error(tip_shape("card", intensity = 0), "no .*intensity", class = "hc_error_style_shape")
    expect_error(tip_style("terminal", shape = tip_shape(intensity = 0.5)), "card", class = "hc_error_style_shape")
    expect_error(tip_style("modern", shape = tip_shape(intensity = 0.5)), "card", class = "hc_error_style_shape")
  })

  it("checks colour with read_colour() and raises hc_error_argument for invalid colours", {
    expect_identical(tip_shape(colour = c(dark = "#93C5FD"))$colour, c(dark = "#93c5fd"))
    for (bad in list(1, c("red", "blue"), c(light = "notacolour"), c(mid = "#111111"), NA_character_)) {
      expect_error(tip_shape(colour = bad), class = "hc_error_argument")
    }
  })

  it("prints as the call that makes it, round-tripping through parse()", {
    expect_identical(format(tip_shape()), "tip_shape()")
    expect_identical(format(tip_shape("offset")), "tip_shape(\"offset\")")
    expect_identical(
      format(tip_shape("offset", intensity = 0.5, colour = c(light = "#1D4ED8", dark = "#93C5FD"))),
      "tip_shape(\"offset\", intensity = 0.5, colour = c(light = \"#1d4ed8\", dark = \"#93c5fd\"))"
    )
    expect_output(expect_identical(print(tip_shape("cut", intensity = -1)), tip_shape("cut", intensity = -1)))
    s <- tip_shape("edge", intensity = 0.25, colour = c(light = "#B45309", dark = "#FBBF24"))
    expect_identical(eval(parse(text = format(s))), s)
  })
})

describe("tip_style(shape =)", {
  it("takes every shape the engine's contract lists, and leaves it to be inherited", {
    expect_null(tip_style()$shape)
    expect_null(tip_style()$shape_intensity)
    expect_null(tip_style()$shape_colour)
  })

  it("treats a plain word identically to tip_shape(<word>)", {
    for (word in shape_names()) {
      expect_identical(tip_style(shape = word), tip_style(shape = tip_shape(word)))
      expect_identical(tag_html(tip_style(shape = word)), tag_html(tip_style(shape = tip_shape(word))))
      expect_identical(
        size_css(tip_style(shape = word), "body"),
        size_css(tip_style(shape = tip_shape(word)), "body")
      )
    }
  })

  it("works when a tip_shape() is passed directly as style =", {
    helper <- tip_shape("cut", intensity = 0.5, colour = "#1D4ED8")
    expect_identical(as_style(helper), tip_style(shape = helper))
    expect_identical(tag_html(helper), tag_html(tip_style(shape = helper)))
  })

  it("refuses a shape the engine does not draw, with the choices", {
    expect_error(tip_style(shape = "attached"), "pill", class = "hc_error_style_shape")
    expect_error(tip_style(shape = "pil"), "Did you mean", class = "hc_error_style_shape")
    expect_error(tip_style(shape = 1), class = "hc_error_argument")
    expect_error(tip_style(shape = c("cut", "pill")), class = "hc_error_argument")
    expect_error(tip_style(shape = NA_character_), class = "hc_error_argument")
    expect_error(tip_style(shape = ""), class = "hc_error_argument")
  })

  it("writes the shape and shape-size as the engine's variables, on the page and on a tag", {
    expect_match(size_css(tip_style(shape = "edge"), "body"), paste0(variable("shape"), ": edge;"), fixed = TRUE)
    expect_match(
      size_css(tip_style(shape = tip_shape("cut", intensity = 0.5)), "body"),
      paste0(variable("shape-size"), ": ", shape_size_px("cut", 0.5), "px;"),
      fixed = TRUE
    )
    tag <- style_tag(tip_style(shape = "pill"))
    expect_false(is.null(tag$attribs[[theme_attribute()]]))
    expect_match(tag_html(tip_style(shape = "pill")), theme_attribute(), fixed = TRUE)
    # Two tags with two shapes, intensities or colours get different markers.
    expect_false(identical(
      style_tag(tip_style(shape = "pill"))$attribs[[theme_attribute()]],
      style_tag(tip_style(shape = "cut"))$attribs[[theme_attribute()]]
    ))
    expect_false(identical(
      style_tag(tip_style(shape = tip_shape("cut", intensity = -1)))$attribs[[theme_attribute()]],
      style_tag(tip_style(shape = tip_shape("cut", intensity = 1)))$attribs[[theme_attribute()]]
    ))
    expect_false(identical(
      style_tag(tip_style(shape = tip_shape("edge", colour = "#1D4ED8")))$attribs[[theme_attribute()]],
      style_tag(tip_style(shape = tip_shape("edge", colour = "#B45309")))$attribs[[theme_attribute()]]
    ))
    expect_identical(size_css(tip_style(), "body"), "")
    # Without a type or preset, an intensity-only style writes no shape-size variable.
    rlang::reset_warning_verbosity("hc-shape-intensity-no-shape")
    expect_warning(
      expect_identical(size_css(tip_style(shape = tip_shape(intensity = 0.5)), "body"), ""),
      class = "hc_warning_style_shape"
    )
  })

  it("edits a preset without changing its shape when type is left out", {
    block_rule <- size_field("shape_size")$by_shape$block
    style <- tip_style("swiss", shape = tip_shape(intensity = 1))
    expect_identical(style$preset, "swiss")
    expect_null(style$shape)
    css <- size_css(style, "body")
    expect_match(css, paste0(variable("shape-size"), ": ", block_rule$max, "px;"), fixed = TRUE)
    expect_no_match(css, paste0(variable("shape"), ":"), fixed = TRUE)
    tag <- style_tag(style)
    expect_identical(tag$attribs[[engine_attribute("set")]], "shape-size")
    # intensity = 0 explicitly writes the engine's usual size.
    css0 <- size_css(tip_style("swiss", shape = tip_shape(intensity = 0)), "body")
    expect_match(css0, paste0(variable("shape-size"), ": ", block_rule$default, "px;"), fixed = TRUE)
  })

  it("writes shape colour in light and dark without a contrast warning", {
    style <- tip_style("swiss", shape = tip_shape("offset", colour = c(light = "#1D4ED8", dark = "#93C5FD")))
    expect_silent(tip_style("swiss", shape = tip_shape("offset", colour = c(light = "#1D4ED8", dark = "#93C5FD"))))
    css <- theme_css(style_theme_for_css(style), "body")
    expect_match(css, paste0(variable("shape-colour"), ": #1d4ed8;"), fixed = TRUE)
    expect_match(css, paste0(variable("shape-colour"), ": #93c5fd;"), fixed = TRUE)
    expect_match(css, "[data-bs-theme=\"dark\"] body", fixed = TRUE)
    expect_match(css, "prefers-color-scheme: dark", fixed = TRUE)
    # A single colour applies to both modes (no dark override needed).
    one <- theme_css(style_theme_for_css(tip_style(shape = tip_shape("edge", colour = "#B45309"))), "body")
    expect_match(one, paste0(variable("shape-colour"), ": #b45309;"), fixed = TRUE)
    expect_no_match(one, "prefers-color-scheme: dark", fixed = TRUE)
    # On a tag, the engine's `set` attribute includes shape-colour.
    expect_match(style_tag(style)$attribs[[engine_attribute("set")]], "shape-colour", fixed = TRUE)
  })

  it("keeps a preset beside it", {
    style <- tip_style("modern", shape = "pill")
    expect_identical(c(style$preset, style$shape), c("modern", "pill"))
  })

  it("merges value by value, the nearer winning", {
    far <- tip_style(
      shape = tip_shape("offset", intensity = 1, colour = c(light = "#1D4ED8", dark = "#1E3A8A")),
      gap = 8
    )
    expect_identical(style_over(tip_style(gap = 4), far)$shape, "offset")
    expect_identical(style_over(tip_style(gap = 4), far)$shape_intensity, 1)
    expect_identical(style_over(tip_style(gap = 4), far)$shape_colour, c(light = "#1d4ed8", dark = "#1e3a8a"))
    expect_identical(style_over(tip_style(shape = "cut"), far)$shape, "cut")
    expect_identical(style_over(tip_style(shape = "cut"), far)$gap, 8L)
    # intensity = 0 overrides a farther intensity = 1.
    expect_identical(style_over(tip_style(shape = tip_shape(intensity = 0)), far)$shape_intensity, 0)
    # Nearer card drops a farther intensity.
    expect_null(style_over(tip_style(shape = "card"), far)$shape_intensity)
    # Tag's shape colour beats page's; dark-only keeps page's light.
    expect_identical(
      style_over(tip_style(shape = tip_shape(colour = "#B45309")), far)$shape_colour,
      c(light = "#b45309")
    )
    expect_identical(
      style_over(tip_style(shape = tip_shape(colour = c(dark = "#93C5FD"))), far)$shape_colour,
      c(light = "#1d4ed8", dark = "#93c5fd")
    )
    # Merging an intensity-only style over a preset resolves against that preset's shape.
    merged <- style_over(tip_style(shape = tip_shape(intensity = 0.5)), tip_style("swiss"))
    expect_match(
      size_css(merged, "body"),
      paste0(variable("shape-size"), ": ", shape_size_px("offset", 0.5), "px;"),
      fixed = TRUE
    )
  })

  it("merges tip_shape(colour =) with theme's shape-colour token, nearest winning", {
    sc_var <- variable("shape-colour")
    token_style <- tip_style(theme = stats::setNames(list("#ff0000"), sc_var))
    helper_style <- tip_style(shape = tip_shape("offset", colour = "#0000ff"))
    # Helper nearer than token: helper wins.
    m1 <- style_over(helper_style, token_style)
    css1 <- theme_css(style_theme_for_css(m1), "body")
    expect_match(css1, paste0(sc_var, ": #0000ff;"), fixed = TRUE)
    expect_no_match(css1, "#ff0000", fixed = TRUE)
    # Token nearer than helper: token wins.
    m2 <- style_over(token_style, helper_style)
    css2 <- theme_css(style_theme_for_css(m2), "body")
    expect_match(css2, paste0(sc_var, ": #ff0000;"), fixed = TRUE)
    expect_no_match(css2, "#0000ff", fixed = TRUE)
    # Both on the same tip_style() call: tip_shape(colour =) wins.
    both <- tip_style(theme = stats::setNames(list("#ff0000"), sc_var), shape = tip_shape("offset", colour = "#0000ff"))
    css3 <- theme_css(style_theme_for_css(both), "body")
    expect_match(css3, paste0(sc_var, ": #0000ff;"), fixed = TRUE)
    expect_no_match(css3, "#ff0000", fixed = TRUE)
  })

  it("gives a dark-only shape colour the light value of a farther token", {
    sc_var <- variable("shape-colour")
    far <- tip_style(theme = stats::setNames(list("#FF0000"), sc_var))
    dark_only <- tip_style(shape = tip_shape(colour = c(dark = "#333333")))
    got <- style_over(dark_only, far)
    expect_identical(got$shape_colour, c(light = "#ff0000", dark = "#333333"))
    expect_null(got$theme$tokens[[sc_var]])
    css <- theme_css(style_theme_for_css(got), "body")
    expect_match(css, paste0(sc_var, ": #ff0000;"), fixed = TRUE)
    expect_match(css, paste0(sc_var, ": #333333;"), fixed = TRUE)
    # A farther colour of the same role still gives its light value, ahead of the token.
    far_both <- tip_style(shape = tip_shape(colour = "#0000FF"), theme = stats::setNames(list("#FF0000"), sc_var))
    expect_identical(style_over(dark_only, far_both)$shape_colour, c(light = "#0000ff", dark = "#333333"))
    # A full pair replaces the token.
    full <- style_over(tip_style(shape = tip_shape(colour = c(light = "#00FF00", dark = "#333333"))), far)
    expect_identical(full$shape_colour, c(light = "#00ff00", dark = "#333333"))
    expect_null(full$theme$tokens[[sc_var]])
  })

  it("says so when a farther token is no colour to stand as the light value of a dark-only shape colour", {
    sc_var <- variable("shape-colour")
    far <- tip_style(theme = stats::setNames(list("4px"), sc_var))
    dark_only <- tip_style(shape = tip_shape(colour = c(dark = "#333333")))
    rlang::reset_warning_verbosity(paste0("hc-colour-token-", sc_var))
    expect_warning(got <- style_over(dark_only, far), "not a colour", class = "hc_warning_style_colour")
    expect_identical(got$shape_colour, c(dark = "#333333"))
    expect_null(got$theme$tokens[[sc_var]])
  })

  it("says so for each role, not once for all", {
    far_join <- tip_style(theme = stats::setNames(list("4px"), variable("join-colour")))
    near_join <- tip_style(join = tip_join("line", colour = c(dark = "#5eead4")))
    far_shape <- tip_style(theme = stats::setNames(list("4px"), variable("shape-colour")))
    near_shape <- tip_style(shape = tip_shape(colour = c(dark = "#333333")))
    rlang::reset_warning_verbosity(paste0("hc-colour-token-", variable("shape-colour")))
    rlang::reset_warning_verbosity(paste0("hc-colour-token-", variable("join-colour")))
    expect_warning(style_over(near_shape, far_shape), class = "hc_warning_style_colour")
    expect_warning(style_over(near_join, far_join), class = "hc_warning_style_colour")
  })

  it("does not bring back a token that a farther style's own colour had already dropped", {
    sc_var <- variable("shape-colour")
    far <- tip_style(theme = stats::setNames(list("#ff0000"), sc_var), shape = tip_shape(colour = c(dark = "#111111")))
    got <- style_over(tip_style(shape = tip_shape(colour = c(dark = "#222222"))), far)
    expect_identical(got$shape_colour, c(dark = "#222222"))
    expect_null(got$theme$tokens[[sc_var]])
  })

  it("prints the shape", {
    expect_identical(format(tip_style("sober", shape = "cut")), "tip_style(\"sober\", shape = \"cut\")")
    expect_identical(
      format(tip_style("swiss", shape = tip_shape("offset", intensity = 1, colour = "#1D4ED8"))),
      "tip_style(\"swiss\", shape = tip_shape(\"offset\", intensity = 1, colour = \"#1d4ed8\"))"
    )
    expect_identical(
      format(tip_style("swiss", shape = tip_shape(intensity = 0))),
      "tip_style(\"swiss\", shape = tip_shape(intensity = 0))"
    )
  })
})

describe("shape = wherever style = goes", {
  it("reaches a table and a target, the target's own shape winning", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      style = tip_style(shape = "offset", gap = 8),
      cells = list(b = tip_spec("{{ b }}", style = tip_style(shape = "edge")))
    )
    css <- dep_css(htmltools::findDependencies(table))
    expect_match(css, paste0(variable("shape"), ": edge;"), fixed = TRUE)
    expect_match(css, paste0(variable("gap"), ": 8px;"), fixed = TRUE)
  })

  it("is written by options(hovercraft.style = ) for every page", {
    withr::local_options(hovercraft.style = tip_style(shape = "offset"))
    expect_match(dep_css(use_hovercraft()), paste0(variable("shape"), ": block;"), fixed = TRUE)
  })

  it("gives way to a preset the page gives, unless the page gives a shape too", {
    withr::local_options(hovercraft.style = tip_style(shape = tip_shape("offset", intensity = 1, colour = "#1D4ED8")))
    own <- function(deps) Filter(function(dep) identical(dep$name, "hc-style"), deps)
    page_css <- dep_css(own(use_hovercraft(style = "lively")))
    expect_match(page_css, paste0(variable("shape"), ": initial;"), fixed = TRUE)
    expect_match(page_css, paste0(variable("shape-size"), ": initial;"), fixed = TRUE)
    expect_match(page_css, paste0(variable("shape-colour"), ": initial;"), fixed = TRUE)
    expect_match(
      dep_css(own(use_hovercraft(style = tip_style("lively", shape = "pill")))),
      paste0(variable("shape"), ": pill;"),
      fixed = TRUE
    )
  })
})

describe("shape_intensity()", {
  it("is the inverse of shape_size_px() for each sized shape", {
    ranges <- size_field("shape_size")$by_shape
    for (engine_word in names(ranges)) {
      r_word <- shape_r_name(engine_word)
      for (intensity in c(-1, -0.5, 0, 0.25, 1)) {
        px <- shape_size_px(r_word, intensity)
        expect_equal(shape_intensity(r_word, px), intensity, info = paste(r_word, intensity))
      }
    }
  })

  it("gives the px of shape_size_px() back at the ends of each range", {
    ranges <- size_field("shape_size")$by_shape
    for (engine_word in names(ranges)) {
      rule <- ranges[[engine_word]]
      r_word <- shape_r_name(engine_word)
      expect_equal(shape_size_px(r_word, shape_intensity(r_word, rule$min)), rule$min, info = r_word)
      expect_equal(shape_size_px(r_word, shape_intensity(r_word, rule$max)), rule$max, info = r_word)
    }
  })

  it("is NA for card, which has no size, and 0 when no size is given", {
    expect_identical(shape_intensity("card", NULL), NA_real_)
    expect_identical(shape_intensity("card", 5), NA_real_)
    expect_identical(shape_intensity("cut"), 0)
  })

  it("is 0 for a size outside the shape's range, as the engine keeps its default size then", {
    rule <- size_field("shape_size")$by_shape$cut
    expect_identical(shape_intensity("cut", rule$max + 1), 0)
    expect_identical(shape_intensity("cut", rule$min - 1), 0)
  })
})

describe("preset_shape() and preset_intensity()", {
  it("name the engine's default shape for a file with no shape, and R's word for block", {
    expect_identical(preset_shape(list()), shape_r_name(size_field("shape")$default))
    expect_identical(preset_shape(list(shape = "block")), "offset")
    expect_identical(preset_shape(list(shape = "cut")), "cut")
    # A file with a size and no shape is a card with a size, never the size read as the shape.
    expect_identical(preset_shape(list(shape_size = 18)), shape_r_name(size_field("shape")$default))
  })

  it("read the size a file sets as an intensity, and 0 when it sets none", {
    expect_identical(preset_intensity(list(shape = "cut")), 0)
    expect_equal(preset_intensity(list(shape = "cut", shape_size = 18)), 0.5)
    expect_equal(preset_intensity(list(shape = "block", shape_size = 0)), -1)
    expect_identical(preset_intensity(list(shape = "card", shape_size = 3)), NA_real_)
  })
})

describe("tip_shape(color = )", {
  it("does what colour does, with one colour or a light and dark pair", {
    one <- "#1D4ED8"
    pair <- c(light = "#1D4ED8", dark = "#93C5FD")
    expect_identical(tip_shape("edge", color = one), tip_shape("edge", colour = one))
    expect_identical(tip_shape("edge", color = pair), tip_shape("edge", colour = pair))
  })

  it("is refused beside colour", {
    expect_error(tip_shape("edge", colour = "red", color = "blue"), "both given", class = "hc_error_style")
  })
})
