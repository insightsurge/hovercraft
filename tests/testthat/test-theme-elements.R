quiet <- function(code) suppressWarnings(code)
read <- function(prop, value) tip_read_prop(value, prop, rlang::current_env())
css_in <- function(prop, value, mode = "light") {
  tip_value_css(read(prop, value), tip_part_props[[prop]]$kind, mode)
}
refuses <- function(prop, value) {
  expect_error(read(prop, value), class = "hovercraft_error_theme", label = paste(prop, deparse(value)))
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
      space = "0.5rem",
      muted = c("#475569", dark = "#cbd5e1"),
      link = "#0f766e",
      accent = "#0f766e",
      focus = "--focus-ring"
    ),
    heading = tip_rect(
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
    badge = tip_rect(fill = "#ecfdf5", colour = "#065f46", border = "#065f46", radius = 99, padding = "0.1em"),
    label = tip_font(colour = "#475569", case = "upper", tracking = 0.05, size = "0.8em"),
    value = tip_font(weight = 600),
    code = tip_rect(
      fill = c("#f1f5f9", dark = "#0f172a"),
      radius = 4,
      font = tip_font(family = "Menlo, monospace", colour = c("#0f172a", dark = "#e2e8f0"), tracking = -0.05)
    ),
    output = tip_rect(padding = 8, radius = "0.25rem"),
    foot = tip_font(size = "0.9em", style = "italic"),
    more = tip_rect(colour = "#0f766e"),
    buttons = tip_rect(colour = "#0f766e", padding = "2px")
  ))
}

describe("the table of names", {
  it("lists each helper's arguments and tip_theme()'s blocks, so no name is typed twice", {
    expect_setequal(tip_formal_names(tip_base), c(tip_helper_props("base"), "color"))
    expect_setequal(tip_formal_names(tip_font), c(tip_helper_props("font"), "color"))
    expect_setequal(tip_formal_names(tip_rect), c(tip_helper_props("rect"), "font", "color"))
    expect_identical(
      setdiff(tip_formal_names(tip_theme), c("light", "dark", "pulse", "mode", "base")),
      names(tip_theme_blocks())
    )
  })

  it("gives every block a helper and every property a kind with a reader", {
    helpers <- vapply(tip_theme_blocks(), function(block) block$helper, "")
    expect_setequal(unique(helpers), c("font", "rect"))
    expect_identical(names(helpers)[helpers == "rect"], c("heading", "badge", "code", "output", "more", "buttons"))
    kinds <- vapply(tip_part_props, function(prop) prop$kind, "")
    expect_true(all(kinds %in% names(tip_kinds())))
    for (kind in tip_kinds()) {
      expect_true(is.function(get(kind$read)))
      expect_true(nzchar(kind$takes))
    }
  })

  it("names the variables from the engine's prefix, as the spec writes them", {
    prefix <- tip_names()$prefix
    expect_identical(prefix, "hovercraft")
    theme <- every_theme()
    vars <- tip_theme_vars(theme, "light")
    expect_identical(
      unname(vars[c(
        "--hovercraft-tip-bg",
        "--hovercraft-tip-font-size",
        "--hovercraft-tip-muted",
        "--hovercraft-tip-title-weight",
        "--hovercraft-tip-code-bg",
        "--hovercraft-tip-code-font",
        "--hovercraft-tip-heading-bleed",
        "--hovercraft-tip-output-pad"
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
    expect_identical(read("space", ".5rem"), ".5rem")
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
    expect_s3_class(got, "hovercraft_font")
    expect_named(got, c("colour", "weight", "case", "tracking"))
    expect_identical(got$case, "upper")
    expect_identical(got$tracking, 0.05)
    expect_s3_class(tip_base(), "hovercraft_base")
    expect_length(tip_rect(), 0L)
    expect_s3_class(tip_rect(font = tip_font(size = 12))$font, "hovercraft_font")
  })

  it("take color as colour, and stop when both are given", {
    expect_identical(tip_rect(color = "red")$colour, c(light = "#ff0000"))
    expect_error(tip_font(colour = "red", color = "blue"), "both given", class = "hovercraft_error_theme")
  })

  it("take nothing in ... and name their arguments", {
    expect_error(tip_font(sise = 3), "sise", class = "hovercraft_error_theme")
    expect_error(tip_base(fill = "#fff", "#000"), "unnamed", class = "hovercraft_error_theme")
    expect_error(tip_rect(bleeds = TRUE), "bleed", class = "hovercraft_error_theme")
  })

  it("say what a value takes, with the range", {
    expect_error(tip_font(size = "1.1"), "px.*em.*rem", class = "hovercraft_error_theme")
    expect_error(tip_font(tracking = 1), "-0.05 to 0.3", class = "hovercraft_error_theme")
    expect_error(tip_base(fill = c("#fff", "#000")), "dark = ", class = "hovercraft_error_theme")
  })

  it("take only a tip_font() as a rect's font, and not the colour twice", {
    expect_error(tip_rect(font = "Menlo"), "tip_font", class = "hovercraft_error_theme")
    expect_error(tip_rect(font = tip_rect()), "tip_font", class = "hovercraft_error_theme")
    expect_error(
      tip_rect(colour = "red", font = tip_font(colour = "blue")),
      "colour.*given twice",
      class = "hovercraft_error_theme"
    )
  })

  it("show the call that makes them again", {
    expect_identical(format(tip_font(weight = 700, case = "upper")), "tip_font(weight = 700, case = \"upper\")")
    expect_identical(format(tip_base()), "tip_base()")
    expect_identical(
      format(tip_base(fill = c("#fff", dark = "#000"), border = c(dark = "#111"), size = 14)),
      "tip_base(fill = c(\"#ffffff\", dark = \"#000000\"), border = c(dark = \"#111111\"), size = \"14px\")"
    )
    rect <- tip_rect(fill = "#f1f5f9", bleed = TRUE, font = tip_font(family = "Menlo, monospace"))
    expect_identical(
      format(rect),
      "tip_rect(fill = \"#f1f5f9\", bleed = TRUE, font = tip_font(family = \"Menlo, monospace\"))"
    )
    for (part in list(rect, tip_base(fill = c("#fff", dark = "#000"), space = 4), tip_font(lineheight = 1.5))) {
      expect_identical(eval(parse(text = format(part))), part)
    }
    expect_output(returned <- print(rect), "tip_rect(fill", fixed = TRUE)
    expect_identical(returned, rect)
    expect_output(print(tip_base(size = 12)), "tip_base(size = \"12px\")", fixed = TRUE)
    expect_output(print(tip_font()), "tip_font()", fixed = TRUE)
  })
})

describe("a theme's parts", {
  it("write the base's and the blocks' variables in a mode, the base first and the blocks in the table's order", {
    theme <- quiet(tip_theme(
      code = tip_rect(fill = c("#f1f5f9", dark = "#0f172a")),
      title = tip_font(weight = 700),
      base = tip_base(radius = 8)
    ))
    prefix <- tip_names()$prefix
    expect_identical(
      tip_parts_vars(theme, "dark"),
      stats::setNames(
        c("8px", "700", "#0f172a"),
        paste0("--", prefix, "-tip-", c("radius", "title-weight", "code-bg"))
      )
    )
    expect_identical(tip_parts_vars(tip_theme(), "light"), character())
  })

  it("list every value with its form and its variable", {
    theme <- quiet(tip_theme(
      light = list(text = "#111111"),
      base = tip_base(fill = "#ffffff"),
      code = tip_rect(radius = 2, font = tip_font(family = "Menlo, monospace"))
    ))
    entries <- tip_theme_entries(theme)
    expect_identical(
      vapply(entries, function(e) e$group, ""),
      c("roles", "base", "blocks/code", "blocks/code/font")
    )
    expect_identical(
      vapply(entries, function(e) e$label, ""),
      c(
        "light = list(text = )",
        "base = tip_base(fill = )",
        "code = tip_rect(radius = )",
        "code = tip_rect(font = tip_font(family = ))"
      )
    )
  })
})

describe("a theme as plain data", {
  it("survives JSON with every helper and property, and gives the same variables in both modes", {
    theme <- every_theme()
    data <- tip_theme_data(theme)
    expect_named(data, c("mode", "base", names(tip_theme_blocks())))
    expect_identical(data$base$fill, list(light = "#ffffff", dark = "#1e293b"))
    for (unbox in c(TRUE, FALSE)) {
      json <- jsonlite::toJSON(data, auto_unbox = unbox)
      back <- quiet(tip_theme_from_data(jsonlite::fromJSON(json, simplifyVector = FALSE)))
      expect_s3_class(back, "hovercraft_theme")
      for (mode in c("light", "dark")) {
        expect_identical(tip_theme_vars(back, mode), tip_theme_vars(theme, mode))
      }
    }
  })

  it("keeps the pulse role a role, since no helper sets it, and reads it back", {
    theme <- quiet(tip_theme(light = list(bg = "#ffffff", pulse = "#c026d3"), dark = list(pulse = "#f0abfc")))
    data <- tip_theme_data(theme)
    expect_identical(data$light, list(pulse = "#c026d3"))
    expect_identical(data$dark, list(pulse = "#f0abfc"))
    expect_identical(data$base$fill, list(light = "#ffffff"))
    back <- quiet(tip_theme_from_data(jsonlite::fromJSON(
      jsonlite::toJSON(data, auto_unbox = TRUE),
      simplifyVector = FALSE
    )))
    for (mode in c("light", "dark")) {
      vars <- tip_theme_vars(theme, mode)
      expect_identical(tip_theme_vars(back, mode)[names(vars)], vars)
    }
  })

  it("folds the roles into the base and the code block", {
    theme <- quiet(tip_theme(
      light = list(bg = "#ffffff", text = "#111111", code_bg = "#eeeeee", radius = 4, font = "Georgia, serif"),
      dark = list(bg = "#222222", font = "Georgia, serif"),
      mode = "dark"
    ))
    data <- tip_theme_data(theme)
    expect_identical(data$mode, "dark")
    expect_identical(data$base$fill, list(light = "#ffffff", dark = "#222222"))
    expect_identical(data$base$colour, list(light = "#111111"))
    expect_identical(data$base$radius, "4px")
    expect_identical(data$base$family, "Georgia, serif")
    expect_identical(data$code$fill, list(light = "#eeeeee"))
    expect_null(data$light)
    back <- quiet(tip_theme_from_data(jsonlite::fromJSON(jsonlite::toJSON(data), simplifyVector = FALSE)))
    expect_identical(tip_theme_vars(back, "dark"), tip_theme_vars(theme, "dark")[names(tip_theme_vars(back, "dark"))])
    expect_setequal(names(tip_theme_vars(back, "dark")), names(tip_theme_vars(theme, "dark")))
  })

  it("keeps a role that is not a colour and differs in dark as a role", {
    theme <- tip_theme(light = list(radius = 4), dark = list(radius = 6, shadow = "none"))
    data <- tip_theme_data(theme)
    expect_identical(data$light, list(radius = "4px"))
    expect_identical(data$dark, list(radius = "6px", shadow = "none"))
    back <- tip_theme_from_data(jsonlite::fromJSON(jsonlite::toJSON(data), simplifyVector = FALSE))
    for (mode in c("light", "dark")) {
      expect_identical(tip_theme_vars(back, mode), tip_theme_vars(theme, mode))
    }
  })

  it("keeps CSS variables set as given", {
    theme <- tip_as_theme(list("--a" = "8px", "--b" = "--c"))
    data <- tip_theme_data(theme)
    expect_identical(data$variables, list("--a" = "8px", "--b" = "var(--c)"))
    back <- tip_theme_from_data(jsonlite::fromJSON(jsonlite::toJSON(data), simplifyVector = FALSE))
    expect_identical(back$tokens, theme$tokens)
  })

  it("checks the data as a call is checked", {
    # A role takes what tip_base() refuses (a corner in percent): it stays a role, and reads back.
    loose <- tip_theme(light = list(radius = "50%", shadow = "none"))
    data <- tip_theme_data(loose)
    expect_identical(data$light, list(radius = "50%"))
    expect_identical(data$base, list(shadow = "none"))
    back <- tip_theme_from_data(jsonlite::fromJSON(jsonlite::toJSON(data, auto_unbox = TRUE), simplifyVector = FALSE))
    expect_identical(tip_theme_css(back), tip_theme_css(loose))
    expect_error(tip_theme_from_data(list(base = list(zzz = 1))), "zzz", class = "hovercraft_error_theme")
    expect_error(tip_theme_from_data(list(title = list(size = 99))), "size", class = "hovercraft_error_theme")
    expect_error(tip_theme_from_data(list(mode = "x")), class = "hovercraft_error_theme")
  })
})

describe("the helpers' errors and printing", {
  it("say what a value takes", {
    expect_snapshot(tip_font(size = "110%"), error = TRUE)
    expect_snapshot(tip_base(fill = c("#fff", "#000")), error = TRUE)
    expect_snapshot(tip_font(case = "UPPER"), error = TRUE)
    expect_snapshot(tip_rect(padding = "50%"), error = TRUE)
    expect_snapshot(tip_font(weight = 750), error = TRUE)
    expect_snapshot(tip_font(style = "oblique"), error = TRUE)
    expect_snapshot(tip_font(tracking = 1), error = TRUE)
    expect_snapshot(tip_font(lineheight = 3), error = TRUE)
    expect_snapshot(tip_font(family = "a; b"), error = TRUE)
    expect_snapshot(tip_base(shadow = "url(x)"), error = TRUE)
    expect_snapshot(tip_rect(bleed = "yes"), error = TRUE)
  })
  it("say ... must be empty, and colour and color are one", {
    expect_snapshot(tip_rect(bleeds = TRUE), error = TRUE)
    expect_snapshot(tip_font(colour = "red", color = "blue"), error = TRUE)
  })
  it("say what a rect's font takes", {
    expect_snapshot(tip_rect(font = "Menlo"), error = TRUE)
    expect_snapshot(tip_rect(colour = "red", font = tip_font(colour = "blue")), error = TRUE)
  })
  it("print each helper", {
    expect_snapshot(tip_base(fill = c("#ffffff", dark = "#1e293b"), size = 14))
    expect_snapshot(tip_font(weight = 700, case = "upper"))
    expect_snapshot(tip_rect(fill = "#f1f5f9", font = tip_font(family = "Menlo, monospace")))
  })
})

describe("the kicker and meta blocks", {
  it("write their own variables, as a title does", {
    theme <- tip_theme(
      kicker = tip_font(case = "upper", size = 12),
      meta = tip_font(colour = c("#334155", dark = "#cbd5e1"))
    )
    vars <- tip_theme_vars(theme, "light")
    expect_identical(
      unname(vars[c("--hovercraft-tip-kicker-case", "--hovercraft-tip-kicker-size", "--hovercraft-tip-meta-ink")]),
      c("uppercase", "12px", "#334155")
    )
    expect_error(tip_theme(kicker = tip_rect()), class = "hovercraft_error_theme")
    expect_error(tip_theme(meta = tip_rect()), class = "hovercraft_error_theme")
  })

  it("measure their words on the heading's fill", {
    warnings <- testthat::capture_warnings(tip_theme(
      mode = "light",
      heading = tip_rect(fill = "#0f766e", colour = "#ffffff"),
      kicker = tip_font(colour = "#0d9488"),
      meta = tip_font(colour = "#ffffff")
    ))
    expect_length(warnings, 1L)
    expect_match(warnings, "kicker words `#0d9488` on the heading fill", fixed = TRUE)
  })

  it("add up with +", {
    sum <- tip_theme(kicker = tip_font(case = "upper")) + tip_theme(kicker = tip_font(weight = 700))
    vars <- tip_theme_vars(sum, "light")
    expect_true(all(c("--hovercraft-tip-kicker-case", "--hovercraft-tip-kicker-weight") %in% names(vars)))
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
    got <- themed(heading = tip_rect(fill = "#0f766e"), kicker = tip_font(case = "upper"))
    # The heading's own words, which the theme leaves to the tip's, are measured too; then the two quiet lines.
    expect_length(got, 3L)
    expect_match(
      paste(got, collapse = " "),
      "kicker words `#475569` on the heading fill `#0f766e` have contrast 1.38:1"
    )
    expect_match(paste(got, collapse = " "), "meta words `#475569` on the heading fill")
  })

  it("take the heading's words first, as the hovercraft tip engine draws them", {
    expect_length(themed(heading = tip_rect(fill = "#0f766e", colour = "#ffffff")), 0L)
  })
})

describe("theme data with a part that is not a named list", {
  it("is refused, not dropped", {
    for (data in list(
      list(base = 1),
      list(code = list(font = 1)),
      list(title = list("bold")),
      list(variables = list("8px")),
      list(variables = "8px")
    )) {
      expect_error(tip_theme_from_data(data), class = "hovercraft_error_theme")
    }
  })
})
