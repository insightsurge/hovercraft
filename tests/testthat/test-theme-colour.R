describe("colour_channels()", {
  it("reads names, hex, rgb() and rgba() text, and three numbers", {
    expect_identical(colour_channels("white"), c(255, 255, 255, 1))
    expect_identical(colour_channels("#102030"), c(16, 32, 48, 1))
    expect_identical(colour_channels("#fff"), c(255, 255, 255, 1))
    expect_identical(colour_channels("rgb(1, 2, 3)"), c(1, 2, 3, 1))
    expect_identical(colour_channels("RGBA(1, 2, 3, 0.5)"), c(1, 2, 3, 0.5))
    expect_identical(colour_channels(c(10, 20, 30)), c(10, 20, 30, 1))
    expect_equal(colour_channels("transparent")[[4]], 0)
  })

  it("refuses what is not a colour, and a number that could be an R palette index", {
    expect_null(colour_channels("notacolour"))
    expect_null(colour_channels(3))
    expect_null(colour_channels(c(1, 2, 300)))
    expect_null(colour_channels("rgb(1, 2)"))
    expect_null(colour_channels("rgb(1, 2, 3, 4)"))
    expect_null(colour_channels("rgb(256, 0, 0)"))
    expect_null(colour_channels("rgba(1, 2, 3, 2)"))
    expect_null(colour_channels("rgb(a, 2, 3)"))
    expect_null(colour_channels("rgb(1, 2, 3"))
    expect_null(colour_channels("rgb(1, 2, 3,)"))
    expect_null(colour_channels("rgba(1, 2, 3, 0.5,)"))
    expect_null(colour_channels(NA_character_))
    expect_null(colour_channels(list()))
  })
})

describe("css_colour()", {
  it("writes #rrggbb in lower case, and rgba() when the colour is not opaque", {
    expect_identical(css_colour("Navy"), "#000080")
    expect_identical(css_colour("rgb(1, 2, 3)"), "#010203")
    expect_identical(css_colour("rgba(0, 0, 0, 0.5)"), "rgba(0, 0, 0, 0.5)")
    expect_identical(css_colour(c(1.5, 2, 3)), "rgba(1.5, 2, 3, 1)")
  })

  it("passes a CSS variable through, as var()", {
    expect_identical(css_colour("--team-blue"), "var(--team-blue)")
    expect_identical(css_colour("var( --team-blue )"), "var( --team-blue )")
    expect_true(is_var("--a1-b_c"))
    expect_false(is_var("--1a"))
    expect_false(is_var(c("--a", "--b")))
  })

  it("gives NULL for what is neither", {
    expect_null(css_colour("nope"))
  })
})

describe("contrast_ratio()", {
  it("is 21:1 for black on white, 1:1 for the same colour, and the same either way round", {
    expect_equal(contrast_ratio("#000000", "#ffffff"), 21)
    expect_equal(contrast_ratio("#777777", "#777777"), 1)
    expect_equal(contrast_ratio("#ffffff", "#000000"), 21)
  })

  it("lays an ink with alpha over the fill", {
    expect_equal(contrast_ratio("rgba(0, 0, 0, 0)", "#ffffff"), 1)
    expect_gt(contrast_ratio("rgba(0, 0, 0, 0.5)", "#ffffff"), 3)
  })

  it("measures the 4.5:1 line the way WCAG does", {
    expect_gt(contrast_ratio("#767676", "#ffffff"), 4.5)
    expect_lt(contrast_ratio("#777777", "#ffffff"), 4.5)
  })
})

describe("css_text()", {
  it("keeps short safe text and trims it", {
    expect_identical(css_text(" 0 4px 14px rgba(0, 0, 0, 0.18) "), "0 4px 14px rgba(0, 0, 0, 0.18)")
    expect_identical(css_text("\"Open Sans\", system-ui, sans-serif"), "\"Open Sans\", system-ui, sans-serif")
  })

  it("refuses what could end a declaration, open a block, add a URL or a comment", {
    for (bad in c(
      "a; b",
      "a}",
      "a{",
      "<b>",
      "a\\b",
      "url(x)",
      "expression(x)",
      "@import x",
      "a/*b*/",
      "",
      NA_character_
    )) {
      expect_null(css_text(bad), info = bad)
    }
    expect_null(css_text(1))
    expect_null(css_text("   "))
  })
})

describe("read_radius()", {
  it("takes pixels, a length and a variable", {
    expect_identical(read_radius(8), "8px")
    expect_identical(read_radius(0), "0px")
    expect_identical(read_radius("0.5rem"), "0.5rem")
    expect_identical(read_radius("4"), "4px")
    expect_identical(read_radius("50%"), "50%")
    expect_identical(read_radius("--r"), "var(--r)")
  })

  it("refuses the rest", {
    for (bad in list(-1, "1;", "px", "1 2", NA_real_, c(1, 2), "calc(1px)")) {
      expect_null(read_radius(bad), info = format(bad))
    }
  })
})

describe("composite_over()", {
  it("lays a translucent colour over a colour, and leaves an opaque one as it is", {
    expect_identical(composite_over("rgba(0, 0, 0, 0.5)", "#ffffff"), "#808080")
    expect_identical(composite_over("#102030", "#ffffff"), "#102030")
    expect_identical(composite_over("rgba(255, 255, 255, 0)", "#1b3a6b"), "#1b3a6b")
  })
})

describe("css_text() and quotes", {
  it("keeps balanced quotes, an apostrophe inside double quotes, and refuses an unclosed quote", {
    expect_identical(css_text("\"Open Sans\", 'Segoe UI', sans-serif"), "\"Open Sans\", 'Segoe UI', sans-serif")
    expect_identical(css_text("\"it's\", serif"), "\"it's\", serif")
    expect_identical(css_text("'a\"b'"), "'a\"b'")
    for (bad in c("Arial\"", "Arial'", "\"a", "'a\"", "\"a' b")) {
      expect_null(css_text(bad), info = bad)
    }
  })
})
