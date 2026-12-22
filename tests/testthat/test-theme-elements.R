quiet <- function(code) suppressWarnings(code)
read <- function(prop, value) read_prop(value, prop, rlang::current_env())
css_in <- function(prop, value, mode = "light") {
  value_css(read(prop, value), part_props[[prop]]$kind, mode)
}
refuses <- function(prop, value) {
  expect_error(read(prop, value), class = "hc_error_theme", label = paste(prop, deparse(value)))
}

# A theme that sets every property of the base and of every block, a rect's font included.
every_theme <- function() {
  quiet(tip_theme(
    mode = "auto",
    base = tip_base(
      fill = c("#ffffff", dark = "#1e293b"),
      colour = c("#0f172a", dark = "#f1f5f9"),
      border = "#e2e8f0",
      family = "Inter, sans-serif",
      size = 14,
      radius = 8,
      shadow = "none",
      inset_shadow = "inset 0 0 0 1px #0f766e",
      border_width = 1.5,
      padding = "0.5rem",
      padding_x = 12,
      muted = c("#475569", dark = "#cbd5e1"),
      link = "#0f766e",
      accent = "#0f766e",
      focus = "--focus-ring"
    ),
    heading = tip_box(
      fill = "#0f766e",
      colour = "#ffffff",
      border = "#0f766e",
      radius = 4,
      padding = 6,
      bleed = TRUE,
      font = tip_font(family = "Georgia, serif", size = "1.1em", weight = 700, style = "italic", case = "title")
    ),
    kicker = tip_font(case = "upper", size = 12, colour = "#ccfbf1"),
    meta = tip_font(style = "italic", colour = "#ccfbf1"),
    title = tip_font(
      family = "Georgia, serif",
      size = 16,
      weight = "bold",
      colour = "#ffffff",
      style = "normal",
      case = "none",
      tracking = 0.02,
      lineheight = 1.2
    ),
    text = tip_font(lineheight = 1.5),
    badge = tip_box(fill = "#ecfdf5", colour = "#065f46", border = "#065f46", radius = 99, padding = "0.1em"),
    label = tip_font(colour = "#475569", case = "upper", tracking = 0.05, size = "0.8em"),
    value = tip_font(weight = 600),
    code = tip_box(
      fill = c("#f1f5f9", dark = "#0f172a"),
      radius = 4,
      font = tip_font(family = "Menlo, monospace", colour = c("#0f172a", dark = "#e2e8f0"), tracking = -0.05)
    ),
    output = tip_box(padding = 8, radius = "0.25rem"),
    foot = tip_font(size = "0.9em", style = "italic"),
    more = tip_box(colour = "#0f766e"),
    buttons = tip_box(colour = "#0f766e", padding = "2px")
  ))
}

describe("the table of names", {
  it("lists each helper's arguments and tip_theme()'s blocks, so no name is typed twice", {
    expect_setequal(formal_names(tip_base), c(helper_props("base"), "color"))
    expect_setequal(formal_names(tip_font), c(helper_props("font"), "color"))
    expect_setequal(formal_names(tip_box), c(helper_props("rect"), "font", "color"))
    expect_identical(
      setdiff(formal_names(tip_theme), c("light", "dark", "pulse", "mode", "base")),
      names(theme_blocks())
    )
  })

  it("gives every block a helper and every property a kind with a reader", {
    helpers <- vapply(theme_blocks(), function(block) block$helper, "")
    expect_setequal(unique(helpers), c("font", "rect"))
    expect_identical(names(helpers)[helpers == "rect"], c("heading", "badge", "code", "output", "more", "buttons"))
    kinds <- vapply(part_props, function(prop) prop$kind, "")
    expect_true(all(kinds %in% names(value_kinds())))
    for (kind in value_kinds()) {
      expect_true(is.function(get(kind$read)))
      expect_true(nzchar(kind$takes))
    }
  })

  it("names the variables from the engine's prefix, as the spec writes them", {
    prefix <- engine_names()$prefix
    expect_identical(prefix, "hc")
    theme <- every_theme()
    vars <- theme_vars(theme, "light")
    expect_identical(
      unname(vars[c(
        "--hc-tip-bg",
        "--hc-tip-font-size",
        "--hc-tip-muted",
        "--hc-tip-title-weight",
        "--hc-tip-code-bg",
        "--hc-tip-code-font",
        "--hc-tip-heading-bleed",
        "--hc-tip-output-pad"
      )]),
      c("#ffffff", "14px", "#475569", "bold", "#f1f5f9", "Menlo, monospace", "1", "8px")
    )
    expect_true(all(startsWith(names(vars), paste0("--", prefix, "-tip-"))))
  })
})

describe("the values", {
  it("read a colour, three numbers as one colour, and a light and dark pair", {
    expect_identical(read("fill", "navy"), c(light = "#000080"))
    expect_identical(read("fill", c(27, 58, 107)), c(light = "#1b3a6b"))
    expect_identical(read("fill", "--brand"), c(light = "var(--brand)"))
    expect_identical(read("fill", c("#fff", dark = "#000")), c(light = "#ffffff", dark = "#000000"))
    expect_identical(read("fill", c(dark = "#000", light = "#fff")), c(light = "#ffffff", dark = "#000000"))
    expect_identical(read("fill", c(dark = "#000")), c(dark = "#000000"))
  })

  it("give a colour per mode: dark falls back to light, and a dark-only colour has no light", {
    expect_identical(css_in("fill", c("#fff", dark = "#000"), "dark"), "#000000")
    expect_identical(css_in("fill", "#fff", "dark"), "#ffffff")
    expect_null(css_in("fill", c(dark = "#000"), "light"))
  })

  it("refuse any other shape of colour", {
    refuses("fill", c("#fff", "#000"))
    refuses("fill", c("#fff", night = "#000"))
    refuses("fill", c(1, dark = 2))
    refuses("fill", c("#fff", dark = "nope"))
    refuses("fill", c(light = "#fff", "#000"))
    refuses("fill", c("#fff", dark = "#000", dark = "#111"))
    refuses("fill", "notacolour")
    refuses("fill", list("#fff"))
  })

  it("read a size in pixels, em or rem within its range", {
    expect_identical(read("size", 14), "14px")
    expect_identical(read("size", 12L), "12px")
    expect_identical(read("size", "40px"), "40px")
    expect_identical(read("size", "0.85em"), "0.85em")
    expect_identical(read("size", "3rem"), "3rem")
    expect_identical(read("size", "--s"), "var(--s)")
    for (bad in list(11, 41, "1.1", "1.1x", "110%", "11px", "41px", "14.px", "0.4em", "3.5rem", NA, c(12, 14), Inf)) {
      refuses("size", bad)
    }
  })

  it("read a length from 0 up, with px, em or rem", {
    expect_identical(read("padding", 0), "0px")
    expect_identical(read("radius", 6.5), "6.5px")
    expect_identical(read("padding", ".5rem"), ".5rem")
    expect_identical(read("padding", "--pad"), "var(--pad)")
    # Text of digits alone is pixels, as a number is (#327).
    expect_identical(read("padding", "1"), "1px")
    for (bad in list(-1, "50%", "1x", "0.px", TRUE)) {
      refuses("padding", bad)
    }
  })

  it("read a weight, a style, a case, a tracking and a line height, and write them as CSS", {
    expect_identical(css_in("weight", 700), "700")
    expect_identical(css_in("weight", "bold"), "bold")
    expect_identical(css_in("style", "italic"), "italic")
    expect_identical(css_in("case", "upper"), "uppercase")
    expect_identical(css_in("case", "lower"), "lowercase")
    expect_identical(css_in("case", "title"), "capitalize")
    expect_identical(css_in("case", "none"), "none")
    expect_identical(css_in("tracking", 0.05), "0.05em")
    expect_identical(css_in("tracking", -0.05), "-0.05em")
    expect_identical(css_in("lineheight", 1.5), "1.5")
    refuses("weight", 750)
    refuses("weight", 1000)
    refuses("weight", "heavy")
    refuses("style", "oblique")
    refuses("case", "UPPER")
    refuses("tracking", 0.31)
    refuses("tracking", "0.1")
    refuses("lineheight", 0.9)
    refuses("lineheight", 2.1)
  })

  it("read a family and a shadow as safe text or a CSS variable, and bleed as TRUE or FALSE", {
    expect_identical(read("family", "Georgia, serif"), "Georgia, serif")
    expect_identical(read("family", "--mono"), "var(--mono)")
    expect_identical(read("shadow", "none"), "none")
    expect_identical(css_in("bleed", TRUE), "1")
    expect_identical(css_in("bleed", FALSE), "0")
    refuses("family", "a; b")
    refuses("shadow", "url(x)")
    refuses("bleed", "yes")
    refuses("bleed", NA)
  })
})

describe("the helpers", {
  it("keep what they are given in the table's order, in its R form", {
    got <- tip_font(weight = 700, case = "upper", colour = "red", tracking = 0.05)
    expect_s3_class(got, "hc_font")
    expect_named(got, c("colour", "weight", "case", "tracking"))
    expect_identical(got$case, "upper")
    expect_identical(got$tracking, 0.05)
    expect_s3_class(tip_base(), "hc_base")
    expect_length(tip_box(), 0L)
    expect_s3_class(tip_box(font = tip_font(size = 12))$font, "hc_font")
  })

  it("set the edge's width and the sides' padding of the base, under the engine's own names (#430)", {
    theme <- tip_theme(base = tip_base(border_width = 1.5, padding = "0.5rem", padding_x = 22))
    for (mode in c("light", "dark")) {
      expect_identical(
        parts_vars(theme, mode),
        c("--hc-tip-line-width" = "1.5px", "--hc-tip-space" = "0.5rem", "--hc-tip-space-x" = "22px")
      )
    }
    # `padding` is one name in both helpers, and each writes its own variable.
    expect_identical(parts_vars(tip_theme(code = tip_box(padding = 6)), "light"), c("--hc-tip-code-pad" = "6px"))
    expect_error(tip_base(space = 8), "space", class = "hc_error_theme")
    for (bad in list(-1, "50%", "wide", c(1, 2), NA)) {
      expect_error(tip_base(border_width = bad), "border_width", class = "hc_error_theme")
      expect_error(tip_base(padding_x = bad), "padding_x", class = "hc_error_theme")
    }
  })

  it("take inner shadows only as inner shadows, in the number the engine draws", {
    line <- "inset 0 0 0 1px rgba(15, 118, 110, 0.5)"
    for (good in list(line, paste(rep(line, 3), collapse = ", "), "0 1px 2px #000 inset", "none", "--glow")) {
      expect_identical(read("inset_shadow", good), if (good == "--glow") "var(--glow)" else good)
    }
    # A comma inside brackets parts no shadows, brackets inside brackets included.
    nested <- "inset 0 0 4px rgba(15, var(--green), 110, var(--clear))"
    expect_identical(read("inset_shadow", nested), nested)
    for (bad in list("0 1px 2px #000", paste0(line, ", 0 1px 2px #000"), paste(rep(line, 4), collapse = ", "), 3, "")) {
      refuses("inset_shadow", bad)
    }
    refuses("inset_shadow", paste0(line, ","))
    # Text a browser would drop, and every shadow of the tip with it.
    for (bad in list("()", "(x)", "inset", "inset #000", "inset 1px", "inset 0 0 0 3", "inset 1px 1px 1px 1px 1px")) {
      refuses("inset_shadow", bad)
    }
    refuses("inset_shadow", paste0("none, ", line))
    err <- expect_error(tip_base(inset_shadow = "0 1px 2px #000"), class = "hc_error_theme")
    expect_match(conditionMessage(err), "inset", fixed = TRUE)
    expect_match(conditionMessage(err), "3 shadows at most", fixed = TRUE)
  })

  it("take a shadow a browser draws, and refuse one it would drop", {
    for (good in list(
      "0 1px 2px #000000",
      "0 6px 18px rgba(15, 23, 42, 0.18), 0 1px 2px red",
      "inset 0 -1px .5em navy",
      "2px 2px",
      "0 0 calc(1px + 2px) black",
      "var(--bs-box-shadow), 0 0 0 1px red",
      "inherit"
    )) {
      expect_identical(read("shadow", good), good)
      # The role of a theme reads it the same way.
      expect_identical(tip_theme(light = list(shadow = good))$light$shadow, good)
    }
    for (bad in list(
      "()",
      "(x)",
      "red",
      "1px",
      "0 0 0 3",
      "0 1px 2px red blue",
      "0 1px 2px red,",
      "none, 0 1px 2px red"
    )) {
      refuses("shadow", bad)
      expect_error(tip_theme(light = list(shadow = bad)), "shadow", class = "hc_error_theme")
    }
  })

  it("write a shadow of none as one that draws nothing, since both shadows are drawn as one CSS list", {
    css <- function(theme) theme_vars(theme, "light")
    both <- css(tip_theme(base = tip_base(shadow = "none", inset_shadow = "inset 0 0 0 1px #000000")))
    expect_identical(both[["--hc-tip-shadow"]], "0 0 transparent")
    expect_identical(both[["--hc-tip-inset-shadow"]], "inset 0 0 0 1px #000000")
    # Given as a role, and with no inner shadow beside it: a tag nearer the tip may bring one.
    expect_identical(css(tip_theme(light = list(shadow = "none")))[["--hc-tip-shadow"]], "0 0 transparent")
    expect_identical(
      css(tip_theme(base = tip_base(inset_shadow = "none")))[["--hc-tip-inset-shadow"]],
      "inset 0 0 transparent"
    )
    expect_identical(
      format(tip_base(shadow = "none", inset_shadow = "none")),
      "tip_base(shadow = \"none\", inset_shadow = \"none\")"
    )
  })

  it("take padding alone as all four sides, as CSS does, over a preset's or a farther value's own sides (#430)", {
    sides <- function(...) parts_vars(tip_theme(base = tip_base(...)), "light")
    expect_identical(sides(padding = 5), c("--hc-tip-space" = "5px", "--hc-tip-space-x" = "5px"))
    expect_identical(sides(padding = 5, padding_x = 9), c("--hc-tip-space" = "5px", "--hc-tip-space-x" = "9px"))
    expect_identical(sides(padding_x = 9), c("--hc-tip-space-x" = "9px"))
    # Left out, nothing about the padding is written, so a preset keeps its own.
    expect_identical(sides(radius = 4), c("--hc-tip-radius" = "4px"))
    # The tag's attribute names both, so they beat a preset given on the same tag.
    look <- style_tag(tip_style("bubble", theme = tip_theme(base = tip_base(padding = 5))))
    expect_setequal(strsplit(look$attribs[[engine_attribute("set")]], " ")[[1]], c("space", "space-x"))
    # It prints as it was given.
    expect_identical(format(tip_base(padding = 5)), "tip_base(padding = \"5px\")")
  })

  it("let the right theme's padding take the left one's sides when two are added (#430)", {
    base <- function(...) tip_theme(base = tip_base(...))
    both <- function(x, y) parts_vars(x + y, "light")
    expect_identical(both(base(padding = 2, padding_x = 20), base(padding = 5)), parts_vars(base(padding = 5), "light"))
    expect_identical(format((base(padding_x = 20) + base(padding = 5))$base), "tip_base(padding = \"5px\")")
    expect_identical(
      both(base(padding = 5), base(padding_x = 20)),
      c("--hc-tip-space" = "5px", "--hc-tip-space-x" = "20px")
    )
    expect_identical(
      both(base(padding_x = 20), base(padding = 5, padding_x = 9)),
      c("--hc-tip-space" = "5px", "--hc-tip-space-x" = "9px")
    )
    # What the right side leaves alone stays the left side's.
    expect_identical(
      both(base(padding_x = 20), base(radius = 4)),
      c("--hc-tip-radius" = "4px", "--hc-tip-space-x" = "20px")
    )
    # Also a side given as a CSS variable of the page.
    listed <- tip_style(theme = list("--hc-tip-space-x" = "20px"))$theme
    expect_identical(theme_vars(listed + base(padding = 5), "light"), parts_vars(base(padding = 5), "light"))
  })

  it("read every length by one rule, as the contract gives each length the same units and least value", {
    props <- engine_contract()$theme$props
    lengths <- Filter(function(prop) prop$kind == "length", part_props)
    suffixes <- unique(unlist(lapply(lengths, function(prop) c(prop$suffix, prop$base_suffix))))
    for (suffix in suffixes) {
      expect_identical(props[[suffix]][c("units", "min")], props$pad[c("units", "min")], info = suffix)
    }
  })

  it("take color as colour, and stop when both are given", {
    expect_identical(tip_box(color = "red")$colour, c(light = "#ff0000"))
    expect_error(tip_font(colour = "red", color = "blue"), "both given", class = "hc_error_theme")
  })

  it("take nothing in ... and name their arguments", {
    expect_error(tip_font(sise = 3), "sise", class = "hc_error_theme")
    expect_error(tip_base(fill = "#fff", "#000"), "unnamed", class = "hc_error_theme")
    expect_error(tip_box(bleeds = TRUE), "bleed", class = "hc_error_theme")
  })

  it("say what a value takes, with the range", {
    expect_error(tip_font(size = "1.1"), "px.*em.*rem", class = "hc_error_theme")
    expect_error(tip_font(tracking = 1), "-0.05 to 0.3", class = "hc_error_theme")
    expect_error(tip_base(fill = c("#fff", "#000")), "dark = ", class = "hc_error_theme")
  })

  it("take only a tip_font() as a rect's font, and not the colour twice", {
    expect_error(tip_box(font = "Menlo"), "tip_font", class = "hc_error_theme")
    expect_error(tip_box(font = tip_box()), "tip_font", class = "hc_error_theme")
    expect_error(
      tip_box(colour = "red", font = tip_font(colour = "blue")),
      "colour.*given twice",
      class = "hc_error_theme"
    )
  })

  it("show the call that makes them again", {
    expect_identical(format(tip_font(weight = 700, case = "upper")), "tip_font(weight = 700, case = \"upper\")")
    expect_identical(format(tip_base()), "tip_base()")
    expect_identical(
      format(tip_base(fill = c("#fff", dark = "#000"), border = c(dark = "#111"), size = 14)),
      "tip_base(fill = c(light = \"#ffffff\", dark = \"#000000\"), border = c(dark = \"#111111\"), size = \"14px\")"
    )
    rect <- tip_box(fill = "#f1f5f9", bleed = TRUE, font = tip_font(family = "Menlo, monospace"))
    expect_identical(
      format(rect),
      "tip_box(fill = \"#f1f5f9\", bleed = TRUE, font = tip_font(family = \"Menlo, monospace\"))"
    )
    for (part in list(
      rect,
      tip_base(fill = c("#fff", dark = "#000"), padding = 4, padding_x = 9),
      tip_font(lineheight = 1.5)
    )) {
      expect_identical(eval(parse(text = format(part))), part)
    }
    expect_output(returned <- print(rect), "tip_box(fill", fixed = TRUE)
    expect_identical(returned, rect)
    expect_output(print(tip_base(size = 12)), "tip_base(size = \"12px\")", fixed = TRUE)
    expect_output(print(tip_font()), "tip_font()", fixed = TRUE)
  })
})

describe("a theme's parts", {
  it("write the base's and the blocks' variables in a mode, the base first and the blocks in the table's order", {
    theme <- quiet(tip_theme(
      code = tip_box(fill = c("#f1f5f9", dark = "#0f172a")),
      title = tip_font(weight = 700),
      base = tip_base(radius = 8)
    ))
    prefix <- engine_names()$prefix
    expect_identical(
      parts_vars(theme, "dark"),
      stats::setNames(
        c("8px", "700", "#0f172a"),
        paste0("--", prefix, "-tip-", c("radius", "title-weight", "code-bg"))
      )
    )
    expect_identical(parts_vars(tip_theme(), "light"), character())
  })

  it("list every value with its form and its variable", {
    theme <- quiet(tip_theme(
      light = list(text = "#111111"),
      base = tip_base(fill = "#ffffff"),
      code = tip_box(radius = 2, font = tip_font(family = "Menlo, monospace"))
    ))
    entries <- theme_entries(theme)
    expect_identical(
      vapply(entries, function(e) e$group, ""),
      c("roles", "base", "blocks/code", "blocks/code/font")
    )
    expect_identical(
      vapply(entries, function(e) e$label, ""),
      c(
        "light = list(text = )",
        "base = tip_base(fill = )",
        "code = tip_box(radius = )",
        "code = tip_box(font = tip_font(family = ))"
      )
    )
  })
})

describe("the helpers' errors and printing", {
  it("say what a value takes", {
    expect_snapshot(tip_font(size = "110%"), error = TRUE)
    expect_snapshot(tip_base(fill = c("#fff", "#000")), error = TRUE)
    expect_snapshot(tip_font(case = "UPPER"), error = TRUE)
    expect_snapshot(tip_box(padding = "50%"), error = TRUE)
    expect_snapshot(tip_font(weight = 750), error = TRUE)
    expect_snapshot(tip_font(style = "oblique"), error = TRUE)
    expect_snapshot(tip_font(tracking = 1), error = TRUE)
    expect_snapshot(tip_font(lineheight = 3), error = TRUE)
    expect_snapshot(tip_font(family = "a; b"), error = TRUE)
    expect_snapshot(tip_base(shadow = "url(x)"), error = TRUE)
    expect_snapshot(tip_box(bleed = "yes"), error = TRUE)
  })
  it("say ... must be empty, and colour and color are one", {
    expect_snapshot(tip_box(bleeds = TRUE), error = TRUE)
    expect_snapshot(tip_font(colour = "red", color = "blue"), error = TRUE)
  })
  it("say what a rect's font takes", {
    expect_snapshot(tip_box(font = "Menlo"), error = TRUE)
    expect_snapshot(tip_box(colour = "red", font = tip_font(colour = "blue")), error = TRUE)
  })
  it("print each helper", {
    expect_snapshot(tip_base(fill = c("#ffffff", dark = "#1e293b"), size = 14))
    expect_snapshot(tip_font(weight = 700, case = "upper"))
    expect_snapshot(tip_box(fill = "#f1f5f9", font = tip_font(family = "Menlo, monospace")))
  })
})

describe("the kicker and meta blocks", {
  it("write their own variables, as a title does", {
    theme <- tip_theme(
      kicker = tip_font(case = "upper", size = 12),
      meta = tip_font(colour = c("#334155", dark = "#cbd5e1"))
    )
    vars <- theme_vars(theme, "light")
    expect_identical(
      unname(vars[c("--hc-tip-kicker-case", "--hc-tip-kicker-size", "--hc-tip-meta-ink")]),
      c("uppercase", "12px", "#334155")
    )
    expect_error(tip_theme(kicker = tip_box()), class = "hc_error_theme")
    expect_error(tip_theme(meta = tip_box()), class = "hc_error_theme")
  })

  it("measure their words on the heading's fill", {
    warnings <- testthat::capture_warnings(tip_theme(
      mode = "light",
      heading = tip_box(fill = "#0f766e", colour = "#ffffff"),
      kicker = tip_font(colour = "#0d9488"),
      meta = tip_font(colour = "#ffffff")
    ))
    expect_length(warnings, 1L)
    expect_match(warnings, "kicker words `#0d9488` on the heading fill", fixed = TRUE)
  })

  it("add up with +", {
    sum <- tip_theme(kicker = tip_font(case = "upper")) + tip_theme(kicker = tip_font(weight = 700))
    vars <- theme_vars(sum, "light")
    expect_true(all(c("--hc-tip-kicker-case", "--hc-tip-kicker-weight") %in% names(vars)))
  })
})

describe("the kicker and meta in a filled heading", {
  themed <- function(...) {
    testthat::capture_warnings(tip_theme(
      mode = "light",
      base = tip_base(fill = "#ffffff", colour = "#0f172a", muted = "#475569"),
      ...
    ))
  }

  it("are measured there with the muted colour, though the theme names neither", {
    got <- themed(heading = tip_box(fill = "#0f766e"), kicker = tip_font(case = "upper"))
    # The heading's own words, which the theme leaves to the tip's, are measured too; then the two quiet lines.
    expect_length(got, 3L)
    expect_match(
      paste(got, collapse = " "),
      "kicker words `#475569` on the heading fill `#0f766e` have contrast 1.38:1"
    )
    expect_match(paste(got, collapse = " "), "meta words `#475569` on the heading fill")
  })

  it("take the heading's words first, as the hovercraft tip engine draws them", {
    expect_length(themed(heading = tip_box(fill = "#0f766e", colour = "#ffffff")), 0L)
  })
})
