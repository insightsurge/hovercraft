skip_if_not_installed("withr")
quiet <- function(code) suppressWarnings(code)
replace_in <- function(x, values) {
  x[names(values)] <- values
  x
}
css_of <- function(theme) theme_css(theme)

describe("tip_theme()", {
  it("stops on the old role names and names the new ones", {
    expect_error(tip_theme(light = list(ink = "#ffffff")), class = "hc_error_theme")
    expect_error(tip_theme(light = list(ink = "#ffffff")), "text")
    expect_error(tip_theme(dark = list(line = "#ffffff")), "border")
    expect_error(tip_theme(light = list(bg = "#fff", ink = "#000", line = "#111")), "text.*border")
    expect_error(tip_theme(light = list(ink = "#000")), "is no longer a role")
    expect_error(tip_theme(light = list(ink = "#000", line = "#111")), "are no longer roles")
  })

  it("writes `text` and `border` as the engine's own variables", {
    css <- theme_css(tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", border = "#111111")))
    expect_match(css, "--hc-tip-ink: #ffffff;", fixed = TRUE)
    expect_match(css, "--hc-tip-line: #111111;", fixed = TRUE)
  })

  it("keeps the roles in order, as CSS, and an empty theme has none", {
    got <- tip_theme(light = list(bg = "navy", text = "white", radius = 8, shadow = "none", font = "Georgia, serif"))
    expect_s3_class(got, "hc_tip_theme")
    expect_identical(
      got$light,
      list(bg = "#000080", text = "#ffffff", radius = "8px", shadow = "none", font = "Georgia, serif")
    )
    expect_identical(tip_theme()$light, list())
    expect_identical(tip_theme()$mode, "auto")
  })

  it("reads a CSS variable in any role", {
    got <- tip_theme(light = list(bg = "--brand", radius = "--r", font = "var(--f)", shadow = "--s"))
    expect_identical(got$light, list(bg = "var(--brand)", radius = "var(--r)", font = "var(--f)", shadow = "var(--s)"))
  })

  it("takes nothing in ... and names the choices for a misspelt role", {
    expect_error(tip_theme(bg = "red"), "must be empty", class = "hc_error_theme")
    expect_error(tip_theme(bg = "red"), class = "hc_error")
    expect_error(tip_theme("red"), "unnamed", class = "hc_error_theme")
    expect_error(tip_theme(light = list(bgg = "red")), "Did you mean", class = "hc_error_theme")
    expect_error(tip_theme(dark = list(zzz = 1)), "not a role", class = "hc_error_theme")
  })

  it("refuses a bad value with an error that says what the role takes", {
    expect_error(tip_theme(light = list(bg = "notacolour")), "colour name", class = "hc_error_theme")
    expect_error(tip_theme(light = list(radius = "1;}")), "pixels", class = "hc_error_theme")
    expect_error(tip_theme(dark = list(font = "a; b")), "font-family", class = "hc_error_theme")
    expect_error(tip_theme(dark = list(shadow = "url(x)")), "box-shadow", class = "hc_error_theme")
  })

  it("refuses a radius with a dot and no digits after it, which CSS drops (#311)", {
    for (bad in c("14.px", "14.", "2.em")) {
      expect_error(tip_theme(light = list(radius = bad)), "pixels", class = "hc_error_theme")
      expect_error(tip_theme(dark = list(radius = bad)), "pixels", class = "hc_error_theme")
    }
    expect_identical(tip_theme(light = list(radius = ".5em"))$light$radius, ".5em")
    expect_identical(tip_theme(light = list(radius = "1.5rem"))$light$radius, "1.5rem")
    expect_identical(tip_theme(light = list(radius = "50%"))$light$radius, "50%")
  })

  it("refuses text with an unbalanced bracket, which would swallow the rules after it", {
    expect_error(tip_theme(light = list(shadow = "0 0 4px rgba(0,0,0")), "box-shadow", class = "hc_error_theme")
    expect_error(tip_theme(base = tip_base(family = "Georgia (")), class = "hc_error_theme")
    expect_error(tip_theme(light = list(shadow = ") 0 (")), "box-shadow", class = "hc_error_theme")
    expect_identical(tip_theme(light = list(font = "'A (b', serif"))$light$font, "'A (b', serif")
  })

  it("adds a dark-only value as it is when the left side has no light value for it", {
    got <- quiet(tip_theme(light = list(radius = 4)) + tip_theme(dark = list(bg = "#000000")))
    expect_null(got$light$bg)
    expect_identical(got$dark$bg, "#000000")
    expect_identical(got$light$radius, "4px")
    pair <- quiet(tip_theme(light = list(radius = 4)) + tip_theme(base = tip_base(fill = c(dark = "#000000"))))
    expect_identical(pair$base$fill, c(dark = "#000000"))
  })

  it("keeps the light value when the right side of `+` gives only the dark one", {
    both <- tip_theme(base = tip_base(fill = c("#ffffff", dark = "#111111")))
    got <- quiet(both + tip_theme(base = tip_base(fill = c(dark = "#000000"))))
    expect_identical(got$base$fill, c(light = "#ffffff", dark = "#000000"))
    got <- quiet(tip_theme(base = tip_base(fill = "#ffffff")) + tip_theme(dark = list(bg = "#000000")))
    expect_identical(c(got$light$bg, got$dark$bg), c("#ffffff", "#000000"))
    got <- quiet(tip_theme(base = tip_base(radius = 8)) + tip_theme(dark = list(radius = 4)))
    expect_identical(c(got$light$radius, got$dark$radius), c("8px", "4px"))
    roles <- tip_theme(light = list(bg = "#ffffff"), dark = list(bg = "#111111"))
    got <- quiet(roles + tip_theme(base = tip_base(fill = c(dark = "#000000"))))
    expect_identical(got$base$fill, c(light = "#ffffff", dark = "#000000"))
  })

  it("measures the kicker and meta on a filled heading", {
    expect_warning(
      tip_theme(mode = "light", base = tip_base(muted = "#6b7280"), heading = tip_box(fill = "#d1d5db")),
      "kicker",
      class = "hc_warning_contrast"
    )
  })

  it("reads a number, or text of whole digits, as pixels in every length, as htmltools::validateCssUnit() does (#327)", {
    for (text in c("8", "12", "0", "100000", "99999999999")) {
      expect_identical(tip_theme(light = list(radius = text))$light$radius, paste0(text, "px"))
      expect_identical(tip_theme(dark = list(radius = text))$dark$radius, paste0(text, "px"))
      expect_identical(tip_base(radius = text)$radius, paste0(text, "px"))
      expect_identical(tip_box(padding = text)$padding, paste0(text, "px"))
      for (arg in c("padding", "padding_x", "border_width")) {
        expect_identical(do.call(tip_base, stats::setNames(list(text), arg))[[arg]], paste0(text, "px"), info = arg)
      }
    }
    expect_identical(tip_base(radius = "007")$radius, "7px")
    expect_identical(tip_base(size = "14")$size, "14px")
    expect_identical(tip_font(size = "14")$size, "14px")
    expect_identical(tip_base(radius = "50%")$radius, "50%")
    # What validateCssUnit() refuses, and what it takes that a length here does not (a sign, a keyword, calc()).
    for (bad in c("14.px", "1.5", ".5", "8 px", "-8", "8;", "eight", "", "auto", "calc(1px + 2px)", "inherit", "8vh")) {
      expect_error(tip_theme(light = list(radius = bad)), class = "hc_error_theme")
      expect_error(tip_base(radius = bad), class = "hc_error_theme")
      expect_error(tip_box(padding = bad), class = "hc_error_theme")
    }
  })

  it("keeps a size of text that is not a size: \"1.1\" is 1.1 px, which is under the 12 px floor", {
    expect_error(tip_base(size = "1.1"), "12", class = "hc_error_theme")
    expect_error(tip_font(size = "1.1"), "12", class = "hc_error_theme")
  })

  it("checks its other arguments", {
    expect_error(tip_theme(mode = "x"), class = "hc_error_theme")
    expect_error(tip_theme(mode = 1), "mode", class = "hc_error_argument")
    expect_error(tip_theme(light = 1), "light", class = "hc_error_argument")
    expect_error(tip_theme(light = list("red")), "light", class = "hc_error_argument")
  })
})

describe("the contrast check", {
  it("warns when the words are below 4.5:1 on the fill, and keeps the colours", {
    expect_warning(
      got <- tip_theme(light = list(bg = "#ffffff", text = "#dddddd")),
      "1.36:1",
      class = "hc_warning_contrast"
    )
    expect_identical(got$light$text, "#dddddd")
  })

  it("names both modes when one pair of colours is used in both", {
    expect_warning(
      tip_theme(light = list(bg = "#ffffff", text = "#dddddd")),
      "light and dark mode",
      class = "hc_warning_contrast"
    )
  })

  it("is quiet at 4.5:1 and above, and measures the code background too", {
    expect_no_warning(tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff")))
    expect_warning(
      tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", code_bg = "#7a9cc6")),
      "code_bg",
      class = "hc_warning_contrast"
    )
  })

  it("measures a role the theme leaves out against the tip a bslib page draws by default", {
    expect_warning(tip_theme(light = list(bg = "#303030")), "text", class = "hc_warning_contrast")
    expect_warning(tip_theme(dark = list(text = "#444444"), mode = "dark"), class = "hc_warning_contrast")
    expect_no_warning(tip_theme(light = list(radius = 4)))
  })

  it("checks each mode the theme uses, and dark falls back to light's roles", {
    expect_warning(
      tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff"), dark = list(text = "#444444")),
      "dark mode",
      class = "hc_warning_contrast"
    )
    expect_no_warning(tip_theme(
      light = list(bg = "#ffffff", text = "#dddddd"),
      mode = "dark",
      dark = list(text = "#000000")
    ))
  })

  it("lays a translucent code background over the tip's fill before it measures", {
    expect_no_warning(
      tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", code_bg = "rgba(255, 255, 255, 0.12)"))
    )
    expect_warning(
      tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", code_bg = "rgba(255, 255, 255, 0.9)")),
      "code_bg",
      class = "hc_warning_contrast"
    )
  })

  it("lays a translucent fill over the page of its mode before it measures", {
    expect_warning(
      tip_theme(light = list(bg = "rgba(0, 0, 0, 0.05)", text = "#ffffff"), mode = "light"),
      class = "hc_warning_contrast"
    )
    expect_no_warning(tip_theme(light = list(bg = "rgba(0, 0, 0, 0.9)", text = "#ffffff"), mode = "light"))
  })

  it("warns once if the option is not TRUE or FALSE, and goes on warning about contrast", {
    withr::local_options(hovercraft.contrast_warnings = "no")
    rlang::reset_warning_verbosity("hc-contrast-option")
    expect_warning(
      expect_warning(
        tip_theme(light = list(bg = "#ffffff", text = "#dddddd")),
        class = "hc_warning_option"
      ),
      class = "hc_warning_contrast"
    )
  })

  it("reads the option in one helper: on by default and for TRUE, off for FALSE, TRUE with a warning otherwise", {
    withr::local_options(hovercraft.contrast_warnings = NULL)
    expect_true(contrast_warnings_on())
    withr::local_options(hovercraft.contrast_warnings = TRUE)
    expect_true(contrast_warnings_on())
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    expect_no_warning(expect_false(contrast_warnings_on()))
    withr::local_options(hovercraft.contrast_warnings = "no")
    rlang::reset_warning_verbosity("hc-contrast-option")
    expect_warning(
      expect_true(contrast_warnings_on()),
      "must be .*TRUE.* or .*FALSE",
      class = "hc_warning_option"
    )
    expect_no_warning(expect_true(contrast_warnings_on()))
  })

  it("skips a CSS variable, which only the browser can read", {
    expect_no_warning(tip_theme(light = list(bg = "--brand", text = "#ffffff")))
    expect_no_warning(tip_theme(light = list(bg = "#ffffff", text = "--ink")))
  })

  it("can be turned off, and silenced alone by its class", {
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    expect_no_warning(tip_theme(light = list(bg = "#ffffff", text = "#dddddd")))
    withr::local_options(hovercraft.contrast_warnings = TRUE)
    got <- withCallingHandlers(
      tip_theme(light = list(bg = "#ffffff", text = "#dddddd")),
      hc_warning_contrast = function(w) invokeRestart("muffleWarning")
    )
    expect_s3_class(got, "hc_tip_theme")
  })
})

describe("theme_roles()", {
  it("lets a dark role replace the light one, and only in dark", {
    theme <- tip_theme(
      light = list(bg = "#111111", text = "#ffffff", radius = 4),
      dark = list(bg = "#eeeeee", text = "#111111"),
      mode = "auto"
    )
    expect_identical(theme_roles(theme, "light"), list(bg = "#111111", text = "#ffffff", radius = "4px"))
    expect_identical(theme_roles(theme, "dark"), list(bg = "#eeeeee", text = "#111111", radius = "4px"))
  })
})

describe("theme_css()", {
  prefix <- engine_names()$prefix
  theme <- quiet(tip_theme(
    light = list(bg = "#1b3a6b", text = "#ffffff", radius = 8),
    dark = list(bg = "#9ec5fe", text = "#0b1f3a")
  ))

  it("writes light on body, the dark roles that differ under data-bs-theme and the visitor's own setting", {
    css <- css_of(theme)
    expect_no_match(css, "<style", fixed = TRUE)
    expect_match(css, "^body \\{")
    expect_match(css, sprintf("--%s-tip-bg: #1b3a6b;", prefix), fixed = TRUE)
    expect_match(css, "[data-bs-theme=\"dark\"] body, body[data-bs-theme=\"dark\"] {", fixed = TRUE)
    expect_match(css, sprintf("--%s-tip-bg: #9ec5fe;", prefix), fixed = TRUE)
    expect_match(css, "@media (prefers-color-scheme: dark)", fixed = TRUE)
    expect_match(css, ":root:not([data-bs-theme]) body {", fixed = TRUE)
  })

  it("never declares a variable on :root, where the engine would read it as inherited", {
    # A page preset sits on the root; a variable on the root too is found equal there and the preset overwrites it.
    expect_no_match(css_of(theme), "(^|\n):root \\{")
    expect_no_match(css_of(quiet(tip_theme(light = list(bg = "#111111"), mode = "dark"))), "(^|\n):root \\{")
  })

  it("scopes a tag's theme to the selector it is given, with no body rule", {
    css <- theme_css(theme, "[data-hc-theme=\"abc\"]")
    expect_match(css, "^\\[data-hc-theme=\"abc\"\\] \\{")
    expect_match(css, "[data-bs-theme=\"dark\"] [data-hc-theme=\"abc\"] {", fixed = TRUE)
    expect_match(css, ":root:not([data-bs-theme]) [data-hc-theme=\"abc\"] {", fixed = TRUE)
    expect_no_match(css, "body", fixed = TRUE)
  })

  it("leaves a role that is the same in dark out of the dark rules", {
    css <- css_of(theme)
    dark <- sub(".*body\\[data-bs-theme=\"dark\"\\] \\{", "", css)
    expect_no_match(sub("@media.*", "", dark), "radius")
  })

  it("writes one rule for a fixed mode, whatever the page says", {
    light <- css_of(quiet(tip_theme(light = list(bg = "#111111"), dark = list(bg = "#eeeeee"), mode = "light")))
    expect_match(light, "^body \\{")
    expect_match(light, "#111111", fixed = TRUE)
    expect_no_match(light, "#eeeeee", fixed = TRUE)
    expect_no_match(light, "prefers-color-scheme", fixed = TRUE)
    dark <- css_of(quiet(tip_theme(
      light = list(bg = "#111111", radius = 4),
      dark = list(bg = "#eeeeee"),
      mode = "dark"
    )))
    expect_match(dark, "#eeeeee", fixed = TRUE)
    expect_match(dark, "radius: 4px", fixed = TRUE)
    expect_no_match(dark, "#111111", fixed = TRUE)
  })

  it("is empty for an empty theme", {
    expect_identical(css_of(tip_theme()), "")
  })

  it("writes every variable the engine's stylesheet reads", {
    css <- readLines(engine_path("www", "tip.css"), warn = FALSE)
    # `pulse` is hovercraft's own role: the pulse layer reads it, the engine does not.
    for (role in setdiff(names(role_variables), "pulse")) {
      variable <- paste0("--", prefix, "-", role_variables[[role]])
      expect_true(any(grepl(variable, css, fixed = TRUE)), info = variable)
    }
    pulse <- readLines(system.file("pulse", "pulse.css", package = "hovercraft"), warn = FALSE)
    expect_true(any(grepl(paste0("--", prefix, "-", role_variables[["pulse"]]), pulse, fixed = TRUE)))
  })

  it("reads the prefix from engine.json", {
    expect_identical(prefix, engine_info()$names$prefix)
    expect_match(engine_info()$names$attribute, sprintf("^data-%s-tip$", prefix))
  })
})

describe("as_theme()", {
  it("passes NULL and a theme through", {
    expect_null(as_theme(NULL))
    theme <- tip_theme(light = list(radius = 2))
    expect_identical(as_theme(theme), theme)
  })

  it("takes a list of roles as one set for both modes", {
    got <- as_theme(list(bg = "#1b3a6b", text = "#ffffff"))
    expect_identical(got$light, list(bg = "#1b3a6b", text = "#ffffff"))
    expect_identical(got$dark, list())
    expect_warning(as_theme(list(bg = "#ffffff", text = "#dddddd")), class = "hc_warning_contrast")
  })

  it("takes a list of CSS variables as they are, and writes them for both modes", {
    prefix <- engine_names()$prefix
    got <- as_theme(list("--hc-tip-bg" = "#123456", "--x" = "0 1px 2px rgba(0, 0, 0, 0.2)", "--y" = "--z"))
    expect_identical(unname(unlist(got$tokens)), c("#123456", "0 1px 2px rgba(0, 0, 0, 0.2)", "var(--z)"))
    expect_identical(as_theme(list("--r" = 8))$tokens, list("--r" = "8px"))
    css <- css_of(got)
    expect_match(css, "--hc-tip-bg: #123456;", fixed = TRUE)
    expect_match(css, "--x: 0 1px 2px rgba(0, 0, 0, 0.2);", fixed = TRUE)
    expect_no_match(css, "dark", fixed = TRUE)
    expect_match(css_of(as_theme(list("--a" = "1px"))), "^body \\{")
    expect_true(nzchar(prefix))
  })

  it("refuses a bad variable name or value, a mix, and what is not a list", {
    expect_error(as_theme(list("--1a" = "red")), "CSS variable name", class = "hc_error_theme")
    expect_error(as_theme(list("--a" = "red; x")), "not valid", class = "hc_error_theme")
    expect_error(as_theme(list(bg = "red", "--a" = "1")), "mixes", class = "hc_error_theme")
    expect_error(as_theme(3), "not a theme", class = "hc_error_theme")
    expect_error(as_theme(list(1, 2)), "not a theme", class = "hc_error_theme")
    expect_error(as_theme(list(bg = "red", bg = "blue")), "not a theme", class = "hc_error_theme")
  })

  it("takes an empty list as an empty theme", {
    expect_identical(css_of(as_theme(list())), "")
  })
})

describe("the colours assumed for a role the theme leaves out", {
  it("are a shade of the page in each mode, and readable", {
    for (mode in c("light", "dark")) {
      expect_gte(contrast_ratio(assumed_colours[[mode]][["text"]], assumed_colours[[mode]][["bg"]]), 4.5)
      # Not the page itself, and not its opposite: a little away from the page colour.
      expect_gt(contrast_ratio(assumed_colours[[mode]][["bg"]], page_colours[[mode]]), 1)
      expect_lt(contrast_ratio(assumed_colours[[mode]][["bg"]], page_colours[[mode]]), 2)
    }
    expect_identical(assumed_colours$light[["bg"]], "#f8f8f8")
    expect_identical(assumed_colours$dark[["bg"]], "#292d34")
  })

  it("measure a theme that sets only text, in light and in dark", {
    # #ffffff on the light fill #f8f8f8 is 1.06:1; #1d1f21 on the dark fill #292d34 is 1.20:1. Each is a pair the old
    # (inverted) assumption would have passed: white on #212529, and dark on #dee2e6.
    expect_warning(
      tip_theme(light = list(text = "#ffffff"), mode = "light"),
      "light mode.*#f8f8f8.*1\\.06:1",
      class = "hc_warning_contrast"
    )
    expect_warning(
      tip_theme(dark = list(text = "#1d1f21"), mode = "dark"),
      "dark mode.*#292d34",
      class = "hc_warning_contrast"
    )
    expect_no_warning(tip_theme(light = list(text = "#1d1f21"), mode = "light"))
    expect_no_warning(tip_theme(dark = list(text = "#dee2e6"), mode = "dark"))
  })

  it("measure a theme that sets only bg against the assumed words", {
    expect_warning(tip_theme(light = list(bg = "#1d1f21"), mode = "light"), "#1d1f21", class = "hc_warning_contrast")
    expect_no_warning(tip_theme(light = list(bg = "#ffffff"), mode = "light"))
  })
})

describe("a bslib theme", {
  skip_if_not_installed("bslib")

  it("becomes a shade of the page: the tertiary background is the fill and the text colour the words", {
    theme <- quiet(as_theme(bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#102a43")))
    expect_s3_class(theme, "hc_tip_theme")
    expect_match(theme$light$text, "^#[0-9a-f]{6}$")
    expect_match(theme$light$bg, "^#[0-9a-f]{6}$")
    expect_false(identical(theme$light$bg, theme$light$text))
    expect_identical(theme$mode, "auto")
    expect_named(theme$dark, c("bg", "text", "border"))
    # The page's own variables, as bslib compiles them: the fill is the one the page's CSS holds, not a copy.
    vars <- bslib::bs_get_variables(
      bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#102a43"),
      c("body-color", "body-tertiary-bg", "body-tertiary-bg-dark", "body-color-dark")
    )
    expect_identical(theme$light$text, css_colour(vars[["body-color"]]))
    expect_identical(theme$light$bg, css_colour(vars[["body-tertiary-bg"]]))
    expect_identical(theme$dark$bg, css_colour(vars[["body-tertiary-bg-dark"]]))
    expect_identical(theme$dark$text, css_colour(vars[["body-color-dark"]]))
    expect_identical(
      theme$light$radius,
      read_radius(bslib::bs_get_variables(
        bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#102a43"),
        "border-radius"
      )[[1]])
    )
  })

  it("gives a light tip on a light theme and a dark one on a dark theme, never the page inverted", {
    got <- quiet(as_theme(bslib::bs_theme(version = 5)))
    lightness <- function(x) sum(colour_channels(x)[1:3])
    expect_gt(lightness(got$light$bg), lightness(got$light$text))
    expect_lt(lightness(got$dark$bg), lightness(got$dark$text))
    # Close to its page: a shade of it, not the opposite colour.
    expect_lt(abs(lightness(got$light$bg) - lightness(page_colours$light)), 30)
    expect_lt(abs(lightness(got$dark$bg) - lightness(page_colours$dark)), 60)
    expect_identical(unname(unlist(got$light[c("bg", "text")])), unname(assumed_colours$light))
    expect_identical(unname(unlist(got$dark[c("bg", "text")])), unname(assumed_colours$dark))
  })

  it("takes the tertiary background and the text colour of each mode", {
    local_mocked_bindings(
      bs_get_variables = function(theme, varnames) {
        stats::setNames(rep(NA_character_, length(varnames)), varnames) |>
          replace_in(c(
            "body-tertiary-bg" = "#f8f9fa",
            "body-color" = "#212529",
            "body-bg" = "#fff",
            "body-tertiary-bg-dark" = "#2b3035",
            "body-color-dark" = "#dee2e6",
            "body-bg-dark" = "#212529"
          ))
      },
      .package = "bslib"
    )
    got <- as_theme(bslib::bs_theme(version = 5))
    expect_identical(got$light[c("bg", "text")], list(bg = "#f8f9fa", text = "#212529"))
    expect_identical(got$dark[c("bg", "text")], list(bg = "#2b3035", text = "#dee2e6"))
  })

  it("makes a shade of the page when the theme has no tertiary background: 8% of the words over the page", {
    local_mocked_bindings(
      bs_get_variables = function(theme, varnames) {
        stats::setNames(rep(NA_character_, length(varnames)), varnames) |>
          replace_in(c(
            "body-color" = "#000000",
            "body-bg" = "#ffffff",
            "body-color-dark" = "#ffffff",
            "body-bg-dark" = "#000000"
          ))
      },
      .package = "bslib"
    )
    got <- as_theme(bslib::bs_theme(version = 5))
    # 8% of 0 over 255 is 255 * 0.92 = 234.6, rounded to 235 (#ebebeb); 8% of 255 over 0 is 20.4, rounded to 20 (#141414).
    expect_identical(got$light$bg, "#ebebeb")
    expect_identical(got$dark$bg, "#141414")
    expect_identical(got$light$text, "#000000")
  })

  it("leaves the fill to the page when there is no tertiary background and no colour to shade", {
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    local_mocked_bindings(
      bs_get_variables = function(theme, varnames) {
        stats::setNames(rep(NA_character_, length(varnames)), varnames) |>
          replace_in(c("body-color" = "#1D1F21"))
      },
      .package = "bslib"
    )
    got <- as_theme(bslib::bs_theme(version = 5))
    expect_null(got$light$bg)
    expect_identical(got$light$text, "#1d1f21")
  })

  it("writes a font that is a bslib variable with a fallback, for a page that does not define it", {
    local_mocked_bindings(
      bs_get_variables = function(theme, varnames) {
        stats::setNames(rep(NA_character_, length(varnames)), varnames) |>
          replace_in(c("font-family-base" = "var(--bs-font-sans-serif)"))
      },
      .package = "bslib"
    )
    got <- as_theme(bslib::bs_theme(version = 5))
    expect_identical(got$light$font, "var(--bs-font-sans-serif, system-ui, sans-serif)")
    expect_match(css_of(got), "tip-font: var(--bs-font-sans-serif, system-ui, sans-serif);", fixed = TRUE)
  })

  it("warns about a font it cannot read, like every other role", {
    local_mocked_bindings(
      bs_get_variables = function(theme, varnames) {
        stats::setNames(rep(NA_character_, length(varnames)), varnames) |>
          replace_in(c("font-family-base" = "a; b"))
      },
      .package = "bslib"
    )
    expect_warning(as_theme(bslib::bs_theme(version = 5)), "font", class = "hc_warning_theme")
  })

  it("takes the font and the corner", {
    theme <- quiet(as_theme(bslib::bs_theme(
      version = 5,
      "border-radius" = "10px",
      "font-family-base" = "Georgia, serif"
    )))
    expect_identical(theme$light$radius, "10px")
    expect_match(theme$light$font, "Georgia")
  })

  it("goes into the dependency like any other theme", {
    deps <- use_hovercraft(style = bslib::bs_theme(version = 5))
    expect_length(deps, 3L)
    expect_identical(deps[[2]]$name, "hc-style")
  })

  it("warns about a value it cannot read and keeps the role at the page's own", {
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    local_mocked_bindings(
      bs_get_variables = function(theme, varnames) {
        stats::setNames(rep(NA_character_, length(varnames)), varnames) |>
          replace_in(c("body-tertiary-bg" = "calc(1px + 2px)", "body-color" = "#222222"))
      },
      .package = "bslib"
    )
    expect_warning(
      got <- as_theme(bslib::bs_theme(version = 5)),
      class = "hc_warning_theme"
    )
    expect_null(got$light$bg)
    expect_identical(got$light$text, "#222222")
  })

  it("needs a bslib that can read the variables", {
    local_mocked_bindings(has_bslib = function() FALSE)
    expect_error(as_theme(bslib::bs_theme(version = 5)), "0.6.0", class = "hc_error_theme")
  })
})

describe("use_hovercraft()", {
  it("is the engine and the runtime with no style, and for a style that sets nothing", {
    expect_length(use_hovercraft(), 2L)
    expect_length(use_hovercraft(style = tip_theme()), 2L)
    expect_length(use_hovercraft(style = tip_style()), 2L)
  })

  it("is the engine and a style dependency, with a theme", {
    deps <- use_hovercraft(style = tip_theme(light = list(radius = 6)))
    expect_length(deps, 3L)
    expect_identical(deps[[1]]$name, "hovercraft")
    expect_identical(deps[[2]]$name, "hc-style")
    expect_identical(deps[[3]]$name, "hc-runtime")
    # The style's own files are the package's, and are versioned with it.
    expect_identical(deps[[2]]$version, hovercraft_version())
    expect_match(dep_css(deps[[2]]), "radius: 6px", fixed = TRUE)
    expect_null(deps[[2]]$script)
    expect_null(deps[[2]]$head)
  })

  it("lets the engine arrive once when tip_on() adds it as well, and keeps the page's style", {
    deps <- htmltools::resolveDependencies(c(
      htmltools::findDependencies(tip_on(htmltools::tags$button("x"), "t")),
      use_hovercraft(style = tip_theme(light = list(radius = 6)))
    ))
    expect_setequal(vapply(deps, function(d) d$name, ""), c("hovercraft", "hc-style", "hc-runtime"))
    expect_length(deps, 3L)
  })

  it("takes a list of CSS variables as the theme of a style", {
    deps <- use_hovercraft(style = tip_style(theme = list("--hc-tip-radius" = "8px")))
    expect_match(dep_css(deps[[2]]), "--hc-tip-radius: 8px;", fixed = TRUE)
  })

  it("has no theme = argument any more", {
    expect_error(use_hovercraft(theme = tip_theme()), "unused argument")
  })
})

describe("printing a theme", {
  it("shows a call that makes it again", {
    theme <- quiet(tip_theme(light = list(bg = "navy", radius = 8), dark = list(bg = "#9ec5fe"), mode = "auto"))
    expect_identical(
      format(theme),
      "tip_theme(light = list(bg = \"#000080\", radius = \"8px\"), dark = list(bg = \"#9ec5fe\"))"
    )
    expect_identical(format(tip_theme()), "tip_theme()")
    expect_identical(
      format(quiet(tip_theme(light = list(bg = "#111111"), mode = "dark"))),
      "tip_theme(light = list(bg = \"#111111\"), mode = \"dark\")"
    )
    expect_output(returned <- print(tip_theme()), "tip_theme()", fixed = TRUE)
    expect_s3_class(returned, "hc_tip_theme")
  })

  it("names the variables of a theme made from CSS variables", {
    expect_identical(
      format(as_theme(list("--a" = "1px", "--b" = "red"))),
      "<tip theme, CSS variables: --a = 1px, --b = #ff0000>"
    )
  })
})

describe("the package's description", {
  it("asks for the bslib version a theme needs", {
    desc <- read.dcf(system.file("DESCRIPTION", package = "hovercraft"), fields = "Suggests")[[1]]
    expect_match(desc, "bslib \\(>= 0.6.0\\)")
  })
})

# The warnings `code` gives, as conditions.
warnings_of <- function(code) {
  got <- list()
  withCallingHandlers(code, warning = function(w) {
    got[[length(got) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  got
}

describe("tip_theme() with the helpers", {
  it("drops a font that sets nothing from its box", {
    expect_identical(tip_box(font = tip_font()), tip_box())
    expect_identical(format(tip_theme(code = tip_box(font = tip_font()))), "tip_theme()")
  })

  it("keeps the base and the blocks in the table's order, and drops a helper that sets nothing", {
    theme <- tip_theme(code = tip_box(radius = 2), base = tip_base(radius = 8), title = tip_font(weight = 700))
    expect_s3_class(theme$base, "hc_base")
    expect_named(theme$blocks, c("title", "code"))
    expect_null(tip_theme(base = tip_base(), title = tip_font())$base)
    expect_length(tip_theme(title = tip_font())$blocks, 0L)
  })

  it("stops on a block given the wrong helper, and names the helper it takes", {
    expect_error(tip_theme(label = tip_box()), "tip_font.*tip_box", class = "hc_error_theme")
    expect_error(tip_theme(code = tip_font(weight = 700)), "tip_box", class = "hc_error_theme")
    expect_error(tip_theme(base = tip_font()), "tip_base", class = "hc_error_theme")
    expect_error(tip_theme(more = "#0f766e"), "tip_box", class = "hc_error_theme")
  })

  it("says that `text` is the text block, and where the colour of the words goes", {
    expect_error(tip_theme(text = "#fff"), "text block.*tip_font", class = "hc_error_theme")
    expect_error(tip_theme(text = "#fff"), "tip_base(colour = )", fixed = TRUE)
    expect_error(tip_theme(title = "#fff"), class = "hc_error_theme")
  })

  it("takes bleed for the heading only", {
    expect_identical(tip_theme(heading = tip_box(bleed = TRUE))$blocks$heading$bleed, TRUE)
    expect_error(tip_theme(code = tip_box(bleed = TRUE)), "heading", class = "hc_error_theme")
  })

  it("stops when a role and a helper set the same thing, and names both", {
    expect_error(
      tip_theme(light = list(bg = "#ffffff"), base = tip_base(fill = "#000000")),
      "light = list(bg = )` and `base = tip_base(fill = )",
      fixed = TRUE
    )
    expect_error(
      tip_theme(dark = list(text = "#ffffff"), base = tip_base(colour = "#000000")),
      "dark = list(text = )` and `base = tip_base(colour = )",
      fixed = TRUE
    )
    expect_error(
      tip_theme(light = list(code_bg = "#ffffff"), code = tip_box(fill = "#eeeeee")),
      "code = tip_box(fill = )",
      fixed = TRUE
    )
    expect_error(
      tip_theme(light = list(font = "Georgia, serif"), base = tip_base(family = "Inter")),
      class = "hc_error_theme"
    )
    # Different things, one each way, are fine.
    expect_no_error(tip_theme(light = list(radius = 4), base = tip_base(fill = "#ffffff", colour = "#111111")))
  })

  it("records whether the call gave a mode", {
    expect_false(tip_theme()$mode_given)
    expect_true(tip_theme(mode = "auto")$mode_given)
  })

  it("shows a call with the base and the blocks that makes it again", {
    theme <- quiet(tip_theme(
      light = list(radius = 4),
      mode = "light",
      base = tip_base(fill = c("#ffffff", dark = "#1e293b"), colour = "#111111"),
      code = tip_box(fill = "#f1f5f9", font = tip_font(family = "Menlo, monospace")),
      title = tip_font(weight = 700)
    ))
    expect_identical(
      format(theme),
      paste(
        "tip_theme(light = list(radius = \"4px\"), mode = \"light\",",
        "base = tip_base(fill = c(light = \"#ffffff\", dark = \"#1e293b\"), colour = \"#111111\"),",
        "title = tip_font(weight = 700),",
        "code = tip_box(fill = \"#f1f5f9\", font = tip_font(family = \"Menlo, monospace\")))"
      )
    )
    again <- quiet(eval(parse(text = format(theme))))
    expect_identical(theme_css(again), theme_css(theme))
  })
})

describe("theme_css() with the helpers", {
  prefix <- engine_names()$prefix

  it("writes the base and the blocks on body after the roles, and the dark values that differ under dark", {
    theme <- quiet(tip_theme(
      light = list(radius = 4),
      base = tip_base(fill = c("#ffffff", dark = "#1e293b"), colour = "#111111"),
      title = tip_font(case = "upper")
    ))
    css <- theme_css(theme)
    light <- sub("\\}.*", "", css)
    expect_match(light, "^body \\{")
    expect_identical(
      regmatches(light, gregexpr("--[a-z-]+", light))[[1]],
      paste0("--", prefix, "-tip-", c("radius", "bg", "ink", "title-case"))
    )
    expect_match(light, "title-case: uppercase;", fixed = TRUE)
    dark <- sub(".*body\\[data-bs-theme=\"dark\"\\] \\{", "", css)
    expect_match(sub("@media.*", "", dark), sprintf("^\n  --%s-tip-bg: #1e293b;\n\\}", prefix))
    expect_match(css, ":root:not([data-bs-theme]) body {", fixed = TRUE)
    expect_no_match(css, "(^|\n):root \\{")
  })

  it("writes a dark-only colour only under dark", {
    css <- theme_css(quiet(tip_theme(base = tip_base(border = c(dark = "#334155")))))
    expect_match(css, "^\\[data-bs-theme")
    expect_match(css, "tip-line: #334155;", fixed = TRUE)
  })

  it("scopes a tag's theme with blocks to its marker", {
    css <- theme_css(tip_theme(code = tip_box(radius = 2)), "[data-hc-theme=\"abc\"]")
    expect_match(css, sprintf("^\\[data-hc-theme=\"abc\"\\] \\{\n  --%s-tip-code-radius: 2px;", prefix))
    expect_no_match(css, "body", fixed = TRUE)
  })

  it("writes the dark value of a pair in a fixed dark mode", {
    css <- theme_css(quiet(tip_theme(base = tip_base(fill = c("#ffffff", dark = "#1e293b")), mode = "dark")))
    expect_match(css, "tip-bg: #1e293b;", fixed = TRUE)
    expect_no_match(css, "#ffffff", fixed = TRUE)
  })
})

describe("the contrast check with the helpers", {
  it("measures the base's fill and words as bg and text, named as the call wrote them", {
    expect_warning(
      tip_theme(base = tip_base(fill = "#ffffff", colour = "#dddddd")),
      "tip's colour `#dddddd` on its fill `#ffffff`",
      class = "hc_warning_contrast"
    )
    expect_warning(
      tip_theme(base = tip_base(fill = "#303030"), mode = "light"),
      "colour `#1d1f21` on its fill `#303030`",
      class = "hc_warning_contrast"
    )
    expect_warning(
      tip_theme(light = list(text = "#dddddd"), base = tip_base(fill = "#ffffff")),
      "text `#dddddd` on its fill",
      class = "hc_warning_contrast"
    )
    expect_no_warning(tip_theme(base = tip_base(fill = "#ffffff", colour = "#111111")))
  })

  it("measures a block's words on its fill, and names the block and every mode once", {
    got <- warnings_of(tip_theme(
      base = tip_base(fill = "#ffffff", colour = "#111111"),
      title = tip_font(colour = "#dddddd")
    ))
    expect_length(got, 1L)
    expect_s3_class(got[[1]], "hc_warning_contrast")
    expect_match(conditionMessage(got[[1]]), "light and dark mode the title words `#dddddd` on the tip's fill")
    expect_warning(
      tip_theme(badge = tip_box(fill = "#dddddd", colour = "#ffffff")),
      "badge words",
      class = "hc_warning_contrast"
    )
    expect_no_warning(tip_theme(badge = tip_box(fill = "#111111", colour = "#ffffff")))
  })

  it("measures the title on the heading's fill, and the heading's words on it", {
    expect_warning(
      tip_theme(heading = tip_box(fill = "#0f766e", colour = "#ffffff"), title = tip_font(colour = "#134e4a")),
      "title words `#134e4a` on the heading fill `#0f766e`",
      class = "hc_warning_contrast"
    )
    expect_warning(
      tip_theme(heading = tip_box(fill = "#0f766e"), mode = "dark"),
      "heading words",
      class = "hc_warning_contrast"
    )
    expect_no_warning(tip_theme(
      heading = tip_box(fill = "#0f766e", colour = "#ffffff"),
      title = tip_font(colour = "#ffffff")
    ))
  })

  it("takes accent for More and the buttons, and measures the shared colours on the fill", {
    said <- function(code) vapply(warnings_of(code), conditionMessage, "")
    expect_match(
      said(tip_theme(more = tip_box(fill = "#eeeeee"), base = tip_base(accent = "#dddddd"))),
      "more words `#dddddd` on its fill `#eeeeee`",
      all = FALSE
    )
    expect_match(
      said(tip_theme(buttons = tip_box(fill = "#eeeeee"), base = tip_base(accent = "#dddddd"))),
      "buttons words `#dddddd` on its fill `#eeeeee`",
      all = FALSE
    )
    for (shared in c("muted", "link", "accent")) {
      args <- stats::setNames(list("#dddddd"), shared)
      expect_warning(
        tip_theme(base = do.call(tip_base, args)),
        sprintf("the %s colour `#dddddd` on the tip's fill", shared),
        class = "hc_warning_contrast"
      )
    }
    # The focus ring is a mark: it needs the contract's lower ratio, and is measured on the tip's fill.
    expect_warning(
      tip_theme(base = tip_base(focus = "#dddddd")),
      "focus ring `#dddddd` on the tip's fill `#f8f8f8`",
      class = "hc_warning_contrast"
    )
  })

  it("warns once when a block takes a colour that is measured elsewhere", {
    # The label is drawn in `muted`, and the title in the heading's words: each is one fault, so one warning.
    got <- warnings_of(tip_theme(
      label = tip_font(case = "upper"),
      foot = tip_font(size = 12),
      base = tip_base(muted = "#dddddd")
    ))
    expect_length(got, 1L)
    expect_match(conditionMessage(got[[1]]), "the muted colour `#dddddd` on the tip's fill")
    got <- warnings_of(tip_theme(
      heading = tip_box(fill = "#0f766e", colour = "#134e4a"),
      title = tip_font(weight = 700)
    ))
    expect_length(got, 1L)
    expect_match(conditionMessage(got[[1]]), "heading words `#134e4a` on its fill `#0f766e`")
  })

  it("draws the title in the heading's words when it has none of its own", {
    expect_no_warning(tip_theme(
      heading = tip_box(fill = "#0f766e", colour = "#ffffff"),
      title = tip_font(weight = 700)
    ))
  })

  it("measures the buttons on a heading that bleeds, unless they have a fill of their own", {
    band <- tip_box(fill = "#0f766e", colour = "#ffffff", bleed = TRUE)
    expect_warning(
      tip_theme(
        heading = band,
        buttons = tip_box(border = "#0f766e"),
        base = tip_base(accent = "#0f766e"),
        mode = "light"
      ),
      "buttons words `#0f766e` on the heading fill `#0f766e`",
      class = "hc_warning_contrast"
    )
    # No buttons block: the accent, then the tip's words, are the buttons' words. The quiet words and the code
    # background are given, so the buttons are the one thing that fails.
    expect_warning(
      tip_theme(
        heading = band,
        light = list(text = "#0f766e", code_bg = "#ffffff"),
        base = tip_base(muted = "#0f766e"),
        mode = "light"
      ),
      "buttons words `#0f766e` on the heading fill",
      class = "hc_warning_contrast"
    )
    # The tip's own quiet words and code background are given, so only the buttons are left to measure.
    expect_no_warning(tip_theme(
      light = list(code_bg = "#134e4a"),
      heading = band,
      base = tip_base(fill = "#0f766e", colour = "#ffffff", accent = "#ffffff", muted = "#ffffff"),
      mode = "light"
    ))
    expect_no_warning(tip_theme(
      heading = band,
      buttons = tip_box(fill = "#ffffff", colour = "#0f766e"),
      base = tip_base(accent = "#0f766e"),
      mode = "light"
    ))
    # A heading that does not bleed leaves the corner to the tip's fill.
    expect_no_warning(tip_theme(
      heading = tip_box(fill = "#0f766e", colour = "#ffffff"),
      base = tip_base(accent = "#0f766e"),
      mode = "light"
    ))
  })

  it("measures the code block on the code_bg role or the assumed code background before the tip's fill", {
    expect_warning(
      tip_theme(
        light = list(code_bg = "#f1f5f9", text = "#111111"),
        code = tip_box(colour = "#e2e8f0"),
        mode = "light"
      ),
      "code words `#e2e8f0` on the tip's code_bg `#f1f5f9`",
      class = "hc_warning_contrast"
    )
    # With neither, the code is drawn on the tip's words mixed 12% over its fill: #1d1f21 over #f8f8f8 is #dedede.
    expect_warning(
      tip_theme(code = tip_box(font = tip_font(colour = "#f8f8f8")), mode = "light"),
      "code words `#f8f8f8` on the code background (the tip's words at 12% over its fill) `#dedede`",
      fixed = TRUE,
      class = "hc_warning_contrast"
    )
  })

  it("measures a code block that sets its words or fill once, with them, not as the code_bg role", {
    # The code's own words on the role's fill are fine, though the tip's words on it would not be.
    expect_no_warning(tip_theme(
      light = list(bg = "#ffffff", text = "#111111", code_bg = "#111111"),
      code = tip_box(colour = "#ffffff")
    ))
    # A preset's code background is replaced by the block's fill. The tip stays light and in one mode, where the words
    # the preset colours itself still read.
    expect_no_warning(tip_style(
      "dense",
      theme = tip_theme(
        base = tip_base(fill = "#ffffff", colour = "#111111"),
        code = tip_box(fill = "#111111", colour = "#ffffff"),
        mode = "light"
      )
    ))
    got <- warnings_of(tip_style(
      "dense",
      theme = tip_theme(
        base = tip_base(fill = "#ffffff", colour = "#111111"),
        code = tip_box(fill = "#111111"),
        mode = "light"
      )
    ))
    expect_length(got, 1L)
    expect_match(conditionMessage(got[[1]]), "code words `#111111` on its fill `#111111`")
  })

  it("measures a colour with no dark one on a fill's dark colour, and a dark-only colour in dark mode", {
    got <- warnings_of(tip_theme(badge = tip_box(fill = c("#ffffff", dark = "#111111"), colour = "#111111")))
    expect_length(got, 1L)
    expect_match(conditionMessage(got[[1]]), "In dark mode the badge words `#111111` on its fill `#111111`")
    got <- warnings_of(tip_theme(label = tip_font(colour = c(dark = "#333333"))))
    expect_length(got, 1L)
    expect_match(conditionMessage(got[[1]]), "In dark mode the label words `#333333`")
  })

  it("does not measure a pair the theme sets no colour of with a block or a shared colour", {
    expect_no_warning(tip_theme(code = tip_box(radius = 2, font = tip_font(family = "Menlo, monospace"))))
    expect_no_warning(tip_theme(title = tip_font(weight = 700), label = tip_font(case = "upper")))
  })

  it("skips a CSS variable, lays a translucent fill over the tip's fill, and can be turned off", {
    expect_no_warning(tip_theme(title = tip_font(colour = "--ink")))
    expect_no_warning(tip_theme(badge = tip_box(fill = "--chip", colour = "#ffffff")))
    # A translucent fill over a fill that is a CSS variable cannot be worked out.
    expect_no_warning(tip_theme(
      base = tip_base(fill = "--page-fill"),
      badge = tip_box(fill = "rgba(255, 255, 255, 0.5)", colour = "#ffffff")
    ))
    # 10% black over white is #e6e6e6, where white words are 1.25:1.
    expect_warning(
      tip_theme(
        base = tip_base(fill = "#ffffff", colour = "#111111"),
        badge = tip_box(fill = "rgba(0, 0, 0, 0.1)", colour = "#ffffff")
      ),
      "#e6e6e6",
      class = "hc_warning_contrast"
    )
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    expect_no_warning(tip_theme(title = tip_font(colour = "#f8f8f8")))
  })

  it("measures the blocks against a preset in tip_style()", {
    assumed <- preset_assumed("sober")
    theme <- quiet(tip_theme(more = tip_box(colour = assumed$light[["bg"]]), mode = "light"))
    expect_warning(tip_style("sober", theme = theme), "more words", class = "hc_warning_contrast")
  })
})

describe("adding themes with +", {
  it("lets the right side win role by role and keeps the left's other roles", {
    left <- quiet(tip_theme(light = list(bg = "#ffffff", text = "#111111"), dark = list(bg = "#000000")))
    right <- quiet(tip_theme(light = list(bg = "#fafafa"), dark = list(text = "#eeeeee")))
    got <- quiet(left + right)
    expect_s3_class(got, "hc_tip_theme")
    expect_identical(got$light, list(bg = "#fafafa", text = "#111111"))
    expect_identical(got$dark, list(bg = "#000000", text = "#eeeeee"))
  })

  it("merges the base and each block property by property, a rect's font too", {
    left <- quiet(tip_theme(
      base = tip_base(fill = "#ffffff", radius = 8),
      code = tip_box(fill = "#f1f5f9", font = tip_font(family = "Menlo, monospace", size = 12))
    ))
    right <- tip_theme(
      base = tip_base(radius = 4),
      code = tip_box(radius = 2, font = tip_font(size = 13)),
      label = tip_font(case = "upper")
    )
    got <- quiet(left + right)
    expect_identical(unclass(got$base), list(fill = c(light = "#ffffff"), radius = "4px"))
    expect_identical(got$blocks$code$radius, "2px")
    expect_identical(got$blocks$code$fill, c(light = "#f1f5f9"))
    expect_identical(unclass(got$blocks$code$font), list(family = "Menlo, monospace", size = "13px"))
    expect_named(got$blocks, c("label", "code"))
    expect_s3_class(got$blocks$code$font, "hc_font")
  })

  it("lets a value set one way replace the left side's value set the other way, in both modes", {
    roles <- quiet(tip_theme(light = list(bg = "#ffffff", text = "#111111"), dark = list(bg = "#000000")))
    helper <- quiet(tip_theme(base = tip_base(fill = "#fafafa")))
    got <- quiet(roles + helper)
    expect_identical(got$light, list(text = "#111111"))
    expect_identical(got$dark, list())
    expect_identical(theme_vars(got, "dark")[[paste0("--", engine_names()$prefix, "-tip-bg")]], "#fafafa")
    back <- quiet(helper + tip_theme(dark = list(bg = "#000000")))
    expect_null(back$base)
    expect_identical(back$dark, list(bg = "#000000"))
    # A rect's colour and its font's colour write one variable: the right side's wins.
    got <- quiet(
      tip_theme(code = tip_box(colour = "#000000")) + tip_theme(code = tip_box(font = tip_font(colour = "#111111")))
    )
    expect_null(got$blocks$code$colour)
    expect_identical(got$blocks$code$font$colour, c(light = "#111111"))
  })

  it("takes the right side's mode only when its call gave one", {
    light <- tip_theme(mode = "light")
    expect_identical((light + tip_theme())$mode, "light")
    expect_identical((light + tip_theme(mode = "auto"))$mode, "auto")
    expect_true((tip_theme() + light)$mode_given)
  })

  it("merges CSS variables name by name", {
    got <- as_theme(list("--a" = "1px", "--b" = "2px")) + as_theme(list("--b" = "3px"))
    expect_identical(got$tokens, list("--a" = "1px", "--b" = "3px"))
    expect_identical(format(got), "<tip theme, CSS variables: --a = 1px, --b = 3px>")
    mixed <- tip_theme(light = list(radius = 2)) + as_theme(list("--x" = "1px"))
    expect_identical(format(mixed), "tip_theme(light = list(radius = \"2px\")) + <tip theme, CSS variables: --x = 1px>")
  })

  it("checks the result's contrast once", {
    left <- quiet(tip_theme(base = tip_base(fill = "#ffffff", colour = "#111111")))
    right <- quiet(tip_theme(title = tip_font(colour = "#dddddd")))
    got <- warnings_of(left + right)
    expect_length(got, 1L)
    expect_s3_class(got[[1]], "hc_warning_contrast")
  })

  it("adds only two themes", {
    expect_error(tip_theme() + 1, "two themes", class = "hc_error_theme")
    expect_error(1 + tip_theme(), class = "hc_error_theme")
    expect_error(+tip_theme(), class = "hc_error_theme")
  })
})

describe("the contrast check of a theme given with a preset that draws its buttons on a chip", {
  # Built against bslib's default tip, so on its own it warns; the checks below are of the style that holds it.
  band <- withCallingHandlers(
    tip_theme(heading = tip_box(fill = "#b91c1c", bleed = TRUE, colour = "#ffffff")),
    hc_warning_contrast = function(w) invokeRestart("muffleWarning")
  )

  it("measures the buttons on the chip, the tip's own fill, not on the band", {
    expect_no_warning(tip_style("modern", theme = tip_theme(heading = tip_box(fill = "#b91c1c", bleed = TRUE))))
    expect_no_warning(tip_style("lively", theme = band))
  })

  it("still measures them on the band for a preset with no chip", {
    got <- testthat::capture_warnings(tip_style("sober", theme = band))
    expect_match(got, "buttons words", all = TRUE)
    expect_gte(length(got), 1L)
  })
})

describe("the contrast check follows the chip a toolbar sets", {
  band <- withCallingHandlers(
    tip_theme(heading = tip_box(fill = "#b91c1c", bleed = TRUE, colour = "#ffffff")),
    hc_warning_contrast = function(w) invokeRestart("muffleWarning")
  )

  it("measures the buttons on the chip when the toolbar turns one on, with a preset that has none or with none", {
    expect_no_warning(tip_style("sober", theme = band, toolbar = tip_toolbar(chip = TRUE)))
    expect_no_warning(tip_style(theme = band, toolbar = tip_toolbar(chip = TRUE)))
  })

  it("measures them on the band again when the toolbar turns a preset's chip off", {
    expect_no_warning(tip_style("modern", theme = band))
    got <- testthat::capture_warnings(tip_style("modern", theme = band, toolbar = tip_toolbar(chip = FALSE)))
    expect_match(got, "buttons words", all = TRUE)
    expect_gte(length(got), 1L)
    none <- testthat::capture_warnings(tip_style(theme = band, toolbar = tip_toolbar(chip = FALSE)))
    expect_match(none, "buttons words", all = TRUE)
  })

  it("leaves a toolbar without a chip as it was", {
    expect_no_warning(tip_style("modern", theme = band, toolbar = tip_toolbar(offset = 0, rounded = TRUE)))
    got <- testthat::capture_warnings(tip_style("sober", theme = band, toolbar = tip_toolbar(offset = 0)))
    expect_match(got, "buttons words", all = TRUE)
  })

  it("measures a table's target on the chip of its own toolbar", {
    expect_identical(preset_assumed("sober", TRUE)$chip, TRUE)
    expect_identical(preset_assumed("modern", FALSE)$chip, FALSE)
    expect_identical(preset_assumed("modern")$chip, TRUE)
    expect_null(preset_assumed("none"))
    expect_identical(preset_assumed(NULL, TRUE)$light, assumed_colours$light)
  })
})

describe("the contrast check of a preset's own words on a fill the theme changes", {
  it("warns for the kicker a preset colours itself, on a band the theme paints", {
    got <- testthat::capture_warnings(tip_style(
      "dense",
      theme = tip_theme(heading = tip_box(fill = "#b91c1c", colour = "#ffffff", bleed = TRUE))
    ))
    expect_match(got, "kicker words", all = FALSE)
    expect_match(got, "on the heading fill `#b91c1c`", all = TRUE)
  })

  it("warns for a preset's words on a tip fill the theme changes, and not for a preset left as it is", {
    expect_no_warning(tip_style("dense", theme = tip_theme(title = tip_font(weight = 700))))
    got <- testthat::capture_warnings(tip_style("dense", theme = tip_theme(base = tip_base(fill = "#0f766e"))))
    expect_match(got, "kicker words", all = FALSE)
  })
})

describe("the contrast check of a preset's muted, link and accent colours on the theme's fill (#382)", {
  said <- function(code) vapply(warnings_of(code), conditionMessage, "")
  oneline <- function(x) gsub("\\s+", " ", x)
  # The preset's focus ring is measured on the theme's fill too (#433); these tests give a ring that passes on the dark
  # fill, so they measure only the colours they name.
  ring <- tip_base(focus = "#ffffff")

  it("warns in light mode, naming the colour, the fill and the ratio, and says to give muted and accent", {
    got <- warnings_of(tip_style(
      "modern",
      theme = tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), base = ring, mode = "light")
    ))
    expect_length(got, 2L)
    for (w in got) {
      expect_s3_class(w, "hc_warning_contrast")
      expect_match(oneline(conditionMessage(w)), "give (muted|link and accent) in `tip_theme\\(base = tip_base\\(")
    }
    text <- oneline(vapply(got, conditionMessage, ""))
    expect_match(
      text,
      "In light mode the preset's muted colour `#525B6C` on the tip's fill `#101418` has contrast 2.71:1",
      fixed = TRUE,
      all = FALSE
    )
    expect_match(
      text,
      "preset's link and accent colours `#1D4ED8` on the tip's fill `#101418` have contrast 2.76:1",
      fixed = TRUE,
      all = FALSE
    )
  })

  it("warns in dark mode, and measures a fill given for light alone in dark too", {
    got <- oneline(said(tip_style(
      "modern",
      theme = tip_theme(dark = list(bg = "#f5f5f5", text = "#111111"), mode = "dark")
    )))
    expect_match(got, "In dark mode the preset's muted colour `#9AA3B5` on the tip's fill `#f5f5f5`", all = FALSE)
    expect_match(got, "preset's link and accent colours `#60A5FA` on the tip's fill `#f5f5f5`", all = FALSE)
    # A fill given for light alone is the fill in dark too, so the dark colours are measured on it.
    both <- oneline(said(tip_style("modern", theme = tip_theme(light = list(bg = "#9AA3B5", text = "#000000")))))
    expect_match(both, "In light mode the preset's muted colour `#525B6C` on the tip's fill `#9aa3b5`", all = FALSE)
    expect_match(both, "In dark mode the preset's muted colour `#9AA3B5` on the tip's fill `#9aa3b5`", all = FALSE)
  })

  it("measures a fill given with tip_base() as the fill", {
    got <- said(tip_style(
      "modern",
      theme = tip_theme(base = tip_base(fill = "#101418", colour = "#f2f2f2"), mode = "light")
    ))
    expect_match(got, "preset's muted colour `#525B6C` on the tip's fill `#101418`", all = FALSE)
  })

  it("does not warn for a preset on its own fill, nor for a theme that leaves the fill alone", {
    for (preset in preset_names()) {
      expect_no_warning(tip_style(preset))
      expect_no_warning(tip_style(preset, theme = tip_theme(title = tip_font(weight = 700))))
    }
    expect_no_warning(tip_style("modern", theme = tip_theme(light = list(bg = "#ffffff"), dark = list(bg = "#171A22"))))
  })

  it("does not warn when the theme gives its own muted, link and accent", {
    own <- tip_base(muted = "#cbd5e1", link = "#ffffff", accent = "#ffffff", focus = "#ffffff")
    expect_no_warning(tip_style(
      "modern",
      theme = tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), base = own, mode = "light")
    ))
    # In dark mode a light fill is where the preset's own pale colours fail, so only `base = own` can prevent the
    # warning: the same theme without it warns, and with dark colours of its own it does not.
    pale <- list(dark = list(bg = "#f5f5f5", text = "#111111"), mode = "dark")
    # The theme gives the rest, so the preset's muted colour is the one that fails.
    rest <- tip_base(link = "#1e3a8a", accent = "#1e3a8a", focus = "#1e3a8a")
    expect_warning(
      tip_style("modern", theme = do.call(tip_theme, c(pale, list(base = rest)))),
      "In dark mode the preset's muted colour",
      class = "hc_warning_contrast"
    )
    own_dark <- tip_base(muted = "#334155", link = "#1e3a8a", accent = "#1e3a8a", focus = "#1e3a8a")
    expect_no_warning(tip_style("modern", theme = do.call(tip_theme, c(pale, list(base = own_dark)))))
  })

  it("measures only the colours the theme leaves out, and its own as before", {
    got <- oneline(said(tip_style(
      "modern",
      theme = tip_theme(
        light = list(bg = "#101418", text = "#f2f2f2"),
        base = tip_base(muted = "#cbd5e1"),
        mode = "light"
      )
    )))
    expect_no_match(got, "preset's muted")
    expect_match(got, "link and accent colours `#1D4ED8`", all = FALSE)
    own <- oneline(said(tip_style(
      "modern",
      theme = tip_theme(
        light = list(bg = "#101418", text = "#f2f2f2"),
        base = tip_base(muted = "#222222"),
        mode = "light"
      )
    )))
    expect_match(own, "the muted colour `#222222` on the tip's fill", all = FALSE)
  })

  it("names in its advice the colours that fail, and following it clears the warning", {
    # What a theme gives for each colour the advice names: a pale colour, readable on the dark fill.
    follow <- function(preset, ...) {
      theme <- function(base = NULL) {
        tip_theme(
          light = list(bg = "#101418", text = "#f2f2f2", code_bg = "#222a33"),
          base = base,
          mode = "light"
        )
      }
      text <- paste(oneline(said(tip_style(preset, theme = theme()))), collapse = " ")
      advised <- regmatches(text, gregexpr("(muted|link|accent)(?= = )", text, perl = TRUE))[[1]]
      expect_gt(length(advised), 0L)
      advice <- stats::setNames(rep(list("#ffffff"), length(unique(advised))), unique(advised))
      expect_no_warning(tip_style(preset, theme = theme(do.call(tip_base, c(advice, list(focus = "#ffffff"))))))
      unique(advised)
    }
    expect_setequal(follow("modern"), c("muted", "link", "accent"))
    # Editorial has no accent colour of its own, so the advice never names one.
    expect_setequal(follow("editorial"), c("muted", "link"))
    # Giving only muted and accent leaves link measured, and the advice then names link alone.
    got <- oneline(said(tip_style(
      "modern",
      theme = tip_theme(
        light = list(bg = "#101418", text = "#f2f2f2"),
        base = tip_base(muted = "#cbd5e1", accent = "#ffffff", focus = "#ffffff"),
        mode = "light"
      )
    )))
    expect_match(got, "give link in `tip_theme(base = tip_base(link = ))`", fixed = TRUE)
  })

  it("is made by tip_on() as by tip_style(), and not for the preset \"none\"", {
    style <- tip_style(
      "modern",
      theme = quiet(tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), base = ring, mode = "light"))
    )
    expect_length(
      warnings_of(tip_style("modern", theme = tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), base = ring))),
      2L
    )
    expect_no_warning(tip_on(htmltools::tags$button("Go"), "Hi", style = style))
    got <- warnings_of(tip_on(
      htmltools::tags$button("Go"),
      "Hi",
      style = tip_style(
        "modern",
        theme = tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), base = ring, mode = "light")
      )
    ))
    expect_length(got, 2L)
    expect_s3_class(got[[1]], "hc_warning_contrast")
    theme <- tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), mode = "light")
    expect_no_warning(tip_style("none", theme = theme))
  })

  it("is measured with no preset as before: the bslib default has no muted colour to measure", {
    expect_no_warning(tip_theme(light = list(bg = "#101418", text = "#f2f2f2"), mode = "light"))
  })
})

describe("the looks stack's review findings", {
  it("takes a radius of 50% in a helper as in a role, and still no percentage for padding", {
    expect_identical(tip_box(radius = "12.5%")$radius, "12.5%")
    expect_error(tip_box(padding = "50%"), class = "hc_error_theme")
  })

  it("prints a style's icons as a call that makes them again", {
    style <- tip_style(toolbar = tip_toolbar(icons = list(pin = htmltools::tags$span("*", class = "p"))))
    again <- eval(parse(text = format(style)))
    expect_identical(again$icons$html, style$icons$html)
  })

  it("merges a row's theme into the table's, value by value", {
    far <- tip_style(theme = tip_theme(base = tip_base(fill = "#0f172a", colour = "#ffffff")))
    near <- tip_style(theme = tip_theme(title = tip_font(weight = 700)))
    got <- style_over(near, far)$theme
    expect_identical(got$base$fill, c(light = "#0f172a"))
    expect_identical(got$blocks$title$weight, 700)
  })

  it("keeps a preset's fill in the mode the theme's fill says nothing about", {
    theme <- tip_theme(heading = tip_box(fill = c(dark = "#000000")), title = tip_font(colour = "#1D4ED8"))
    expect_warning(tip_style("modern", theme = theme), "light mode", class = "hc_warning_contrast")
  })

  it("copies the focus colour to the More button beside the tip", {
    expect_true(part_var(NULL, "focus") %in% more_look())
  })
})

describe("the pulse role", {
  it("is a colour role with a light and a dark value, written as its own variable", {
    theme <- tip_theme(light = list(pulse = "#c026d3"), dark = list(pulse = "#f0abfc"))
    expect_identical(theme$light$pulse, "#c026d3")
    expect_identical(theme_vars(theme, "light")[["--hc-tip-pulse"]], "#c026d3")
    expect_identical(theme_vars(theme, "dark")[["--hc-tip-pulse"]], "#f0abfc")
    css <- css_of(theme)
    expect_match(css, "--hc-tip-pulse: #c026d3;", fixed = TRUE)
    expect_match(css, "--hc-tip-pulse: #f0abfc;", fixed = TRUE)
  })

  it("is used in dark mode too when only the light value is given", {
    theme <- tip_theme(light = list(pulse = "navy"))
    expect_identical(theme_vars(theme, "dark")[["--hc-tip-pulse"]], "#000080")
  })

  it("takes a colour or a CSS variable, and refuses anything else with the role's name", {
    expect_identical(tip_theme(light = list(pulse = "--brand"))$light$pulse, "var(--brand)")
    expect_error(tip_theme(light = list(pulse = "wobbly")), "pulse", class = "hc_error_theme")
    expect_error(tip_theme(dark = list(pulse = 12)), "pulse", class = "hc_error_theme")
  })

  it("is named among the roles when a role is misspelt", {
    expect_error(tip_theme(light = list(pulsee = "#fff")), "pulse", class = "hc_error_theme")
  })

  it("is a role, not an argument: every role given as an argument says where it goes", {
    for (role in setdiff(names(role_variables), c("text", "pulse"))) {
      args <- stats::setNames(list("#c026d3"), role)
      error <- expect_error(do.call(tip_theme, args), class = "hc_error_theme", info = role)
      expect_match(conditionMessage(error), sprintf("light = list(%s = )", role), fixed = TRUE, info = role)
      expect_match(conditionMessage(error), sprintf("dark = list(%s = )", role), fixed = TRUE, info = role)
    }
    # An argument that is no role keeps the plain message.
    expect_error(tip_theme(colour = "#fff"), "must be empty", class = "hc_error_theme")
  })

  it("adds with +, the right side winning, as another role does", {
    got <- tip_theme(light = list(pulse = "#c026d3")) + tip_theme(light = list(pulse = "#0891b2"))
    expect_identical(got$light$pulse, "#0891b2")
    keep <- tip_theme(light = list(pulse = "#c026d3")) + tip_theme(dark = list(pulse = "#f0abfc"))
    expect_identical(keep$light$pulse, "#c026d3")
    expect_identical(keep$dark$pulse, "#f0abfc")
  })

  it("reaches a style as a theme or a list of roles, then a tag's marker and a page's CSS", {
    style <- tip_style(theme = list(pulse = "#c026d3"))
    expect_identical(style$theme$light$pulse, "#c026d3")
    expect_match(dep_css(style_page_dependency(style)), "body {\n  --hc-tip-pulse: #c026d3;", fixed = TRUE)
    tag <- style_tag(tip_style(theme = tip_theme(light = list(pulse = "#c026d3"))))
    expect_match(dep_css(tag$deps), "--hc-tip-pulse: #c026d3;", fixed = TRUE)
    expect_match(dep_css(tag$deps), tag$attribs[[theme_attribute()]], fixed = TRUE)
  })
})

describe("tip_theme(pulse =)", {
  it("is one colour for both modes, or a light and dark pair, and means the role", {
    same <- tip_theme(light = list(pulse = "#c026d3"), dark = list(pulse = "#f0abfc"))
    expect_identical(tip_theme(pulse = c("#c026d3", dark = "#f0abfc")), same)
    expect_identical(tip_theme(pulse = c(light = "#c026d3", dark = "#f0abfc")), same)
    one <- tip_theme(pulse = "#c026d3")
    expect_identical(one$light$pulse, "#c026d3")
    expect_identical(one$dark$pulse, "#c026d3")
    expect_identical(theme_vars(one, "dark")[["--hc-tip-pulse"]], "#c026d3")
    expect_identical(tip_theme(pulse = c(light = "#c026d3"))$dark$pulse, "#c026d3")
    expect_identical(tip_theme(pulse = c(dark = "#f0abfc"))$dark$pulse, "#f0abfc")
    expect_null(tip_theme(pulse = c(dark = "#f0abfc"))$light$pulse)
    expect_identical(tip_theme(pulse = "navy")$light$pulse, "#000080")
    expect_identical(tip_theme(pulse = "--brand")$light$pulse, "var(--brand)")
    expect_identical(tip_theme(pulse = NULL), tip_theme())
  })

  it("keeps the other roles and merges with +, the right side winning in both modes", {
    got <- tip_theme(light = list(radius = 8), pulse = "#c026d3") + tip_theme(pulse = c("#0891b2", dark = "#67e8f9"))
    expect_identical(got$light, list(radius = "8px", pulse = "#0891b2"))
    expect_identical(got$dark$pulse, "#67e8f9")
    expect_identical(tip_theme(pulse = "#c026d3", mode = "dark")$mode, "dark")
  })

  it("is given one way, and a bad value says what a colour takes", {
    expect_error(
      tip_theme(light = list(pulse = "#c026d3"), pulse = "#0891b2"),
      "same thing",
      class = "hc_error_theme"
    )
    expect_error(tip_theme(dark = list(pulse = "#c026d3"), pulse = "#0891b2"), class = "hc_error_theme")
    expect_error(tip_theme(pulse = "wobbly"), "colour name", class = "hc_error_theme")
    expect_error(tip_theme(pulse = c("#fff", "#000", "#111")), class = "hc_error_theme")
    expect_error(tip_theme(pulse = c(bright = "#fff")), class = "hc_error_theme")
  })

  it("prints as the roles it means", {
    expect_identical(
      format(tip_theme(pulse = c("#c026d3", dark = "#f0abfc"))),
      "tip_theme(light = list(pulse = \"#c026d3\"), dark = list(pulse = \"#f0abfc\"))"
    )
  })
})

describe("the contrast pairs of the engine's contract (#433)", {
  rules <- engine_contract()$presets_fields$contrast

  it("knows every pair the contract declares, measured or not", {
    pairs <- vapply(rules$pairs, function(p) p$pair, "")
    expect_setequal(c(contrast_measured, contrast_unmeasured), pairs)
    expect_length(intersect(contrast_measured, contrast_unmeasured), 0L)
  })

  it("takes each pair's ratio from the contract", {
    for (p in rules$pairs) {
      expect_identical(contrast_needs(p$pair), p$needs)
    }
  })

  said <- function(code) vapply(warnings_of(code), conditionMessage, "")

  it("measures the quiet words the engine mixes when no muted colour is given, in light and dark", {
    # 78% of #6b6b6b (107) over #ffffff (255) is 139.56, so #8c8c8c, 3.36:1 on white; the words alone are 5.33:1.
    expect_warning(
      tip_theme(light = list(bg = "#ffffff", text = "#6b6b6b"), mode = "light"),
      "quiet words `#8c8c8c`",
      class = "hc_warning_contrast"
    )
    # In dark mode, 78% of #8a8a8a (138) over black is #6c6c6c, 4.00:1; the words alone are 6.08:1.
    expect_warning(
      tip_theme(dark = list(bg = "#000000", text = "#8a8a8a"), mode = "dark"),
      "In dark mode the quiet words `#6c6c6c`",
      class = "hc_warning_contrast"
    )
    expect_no_match(
      said(tip_theme(light = list(bg = "#ffffff", text = "#6b6b6b"), base = tip_base(muted = "#595959"))),
      "quiet words"
    )
    # A preset's own muted colour is drawn, so the quiet words are not.
    expect_no_match(
      said(tip_style("modern", theme = tip_theme(light = list(text = "#6b6b6b"), mode = "light"))),
      "quiet words"
    )
  })

  it("measures the code background the engine mixes when none is given", {
    # 12% of #767676 (118) over #ffffff is 238.56, so #efefef; the words are 4.54:1 on white, 3.95:1 on it.
    words <- list(bg = "#ffffff", text = "#767676")
    ring <- tip_base(muted = "#595959")
    expect_warning(
      tip_theme(light = words, base = ring, mode = "light"),
      "code background `#efefef`",
      class = "hc_warning_contrast"
    )
    given <- list(
      role = tip_theme(light = c(words, code_bg = "#ffffff"), base = ring, mode = "light"),
      block = tip_theme(light = words, base = ring, code = tip_box(fill = "#ffffff"), mode = "light")
    )
    for (theme in given) {
      expect_no_warning(theme_contrast(theme, NULL))
    }
    # dense has a code background of its own: that one is measured, not a mix.
    expect_no_match(
      said(tip_style("dense", theme = tip_theme(light = list(text = "#707070"), mode = "light"))),
      "code background"
    )
  })

  it("leaves the mixes alone when the words already fail on the fill", {
    got <- said(tip_theme(light = list(bg = "#ffffff", text = "#dddddd"), mode = "light"))
    expect_length(got, 1L)
    expect_match(got, "text `#dddddd` on its bg `#ffffff`")
  })

  it("measures the focus ring the theme gives, a dark mode that leaves it out taking light's", {
    # #555555 is 7.46:1 on white and 2.82:1 on black.
    got <- said(tip_theme(
      light = list(bg = "#ffffff"),
      dark = list(bg = "#000000"),
      base = tip_base(focus = "#555555")
    ))
    expect_match(got, "In dark mode the focus ring `#555555` on the tip's fill `#000000`", all = FALSE, fixed = TRUE)
    expect_no_match(got, "In light mode the focus ring", fixed = TRUE)
    expect_no_warning(tip_theme(base = tip_base(focus = "--brand-ring")))
  })

  it("measures the preset's focus ring on a fill the theme gives, and names the argument to give", {
    got <- said(tip_style(
      "modern",
      theme = tip_theme(
        light = list(bg = "#101418", text = "#f2f2f2"),
        base = tip_base(muted = "#cbd5e1", link = "#ffffff", accent = "#ffffff"),
        mode = "light"
      )
    ))
    expect_length(got, 1L)
    expect_match(got, "preset's focus ring `#1D4ED8` on the tip's fill `#101418` has contrast 2.76:1", fixed = TRUE)
    expect_match(got, "give `tip_theme(base = tip_base(focus = ))`", fixed = TRUE)
  })

  it("never measures an edge: the tip's, a block's, or a preset's on the theme's fill", {
    expect_no_warning(tip_theme(light = list(bg = "#ffffff", border = "#eeeeee"), mode = "light"))
    expect_no_warning(tip_theme(base = tip_base(border = "#eeeeee")))
    expect_no_warning(tip_theme(badge = tip_box(border = "#eeeeee"), buttons = tip_box(border = "#eeeeee")))
    # sober's edge #59626D and its badge's are 1.82:1 on this navy.
    own <- tip_base(muted = "#dbeafe", link = "#dbeafe", accent = "#dbeafe")
    expect_no_warning(tip_style("sober", theme = tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff"), base = own)))
  })

  it("turns the new pairs off with the option, as the others", {
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    expect_no_warning(tip_theme(light = list(bg = "#ffffff", text = "#6b6b6b")))
    expect_no_warning(tip_theme(base = tip_base(focus = "#dddddd")))
  })

  it("leaves a bslib theme's border alone, and measures its quiet words", {
    skip_if_not_installed("bslib")
    expect_no_warning(as_theme(bslib::bs_theme(version = 5)))
    # minty's words are 6.54:1 on its tertiary fill, its quiet words 3.91:1.
    expect_warning(
      as_theme(bslib::bs_theme(version = 5, preset = "minty")),
      "In light mode the quiet words",
      class = "hc_warning_contrast"
    )
  })

  it("measures a code block's own words on the code background the engine mixes when none is given", {
    # 12% of black over white is 224.4, so #e0e0e0; #6f6f6f is 4.97:1 on white but 3.81:1 on it.
    expect_warning(
      tip_theme(
        light = list(bg = "#ffffff", text = "#000000"),
        base = tip_base(muted = "#444444"),
        code = tip_box(colour = "#6f6f6f"),
        mode = "light"
      ),
      "code words `#6f6f6f` on the code background (the tip's words at 12% over its fill) `#e0e0e0`",
      fixed = TRUE,
      class = "hc_warning_contrast"
    )
  })

  it("measures the title's icon of a preset that draws one, on the heading's fill, in light and dark", {
    # terminal draws a title icon in its accent (#6A3FC9, dark #BD93F9); a heading filled with the accent hides it.
    got <- said(tip_style(
      "terminal",
      theme = tip_theme(heading = tip_box(fill = c(light = "#6A3FC9", dark = "#BD93F9")))
    ))
    expect_match(
      got,
      "In light mode the title's icon `#6A3FC9` on the heading fill `#6a3fc9`",
      all = FALSE,
      fixed = TRUE
    )
    expect_match(
      got,
      "In dark mode the title's icon `#BD93F9` on the heading fill `#bd93f9`",
      all = FALSE,
      fixed = TRUE
    )
    expect_match(got, "colour in `tip_theme(base = tip_base(accent = ))`", all = FALSE, fixed = TRUE)
    # modern draws no title icon, so the same heading says nothing about one.
    expect_no_match(
      said(tip_style("modern", theme = tip_theme(heading = tip_box(fill = c(light = "#1D4ED8", dark = "#60A5FA"))))),
      "title's icon"
    )
  })

  it("holds the words of the contrast preset to 7:1, in light and dark (#505)", {
    # The preset's own promise, above the 4.5:1 the check asks of every theme.
    file <- preset_file("contrast")
    for (mode in c("light", "dark")) {
      look <- file[[mode]]
      words <- look[c("ink", "muted", "link", "accent")]
      # What the blocks give their words themselves, and code: the words on the fill the engine mixes from them.
      words <- c(words, Filter(Negate(is.null), lapply(file$blocks, function(block) block[[mode]]$ink)))
      for (name in names(words)) {
        expect_gte(contrast_ratio(words[[name]], look$bg), 7, label = paste(name, mode))
      }
      expect_true(all(vapply(file$blocks, function(block) is.null(block[[mode]]$bg), NA)))
      code <- contrast_mix(look$ink, contrast_rules()$code_share, look$bg)
      expect_gte(contrast_ratio(look$ink, code), 7, label = paste("code", mode))
      # The edge and the focus ring are marks, not words; they pass it as well.
      expect_gte(contrast_ratio(look$line, look$bg), 7, label = paste("edge", mode))
      expect_gte(contrast_ratio(look$focus, look$bg), 7, label = paste("focus", mode))
    }
  })

  it("keeps every shipped preset quiet on its own colours, in light and dark", {
    # The theme gives the preset's own fill, so the preset's words, marks and mixes are all measured on it.
    for (preset in preset_names()) {
      file <- preset_file(preset)
      theme <- tip_theme(light = list(bg = file$light$bg), dark = list(bg = file$dark$bg))
      said <- vapply(warnings_of(tip_style(preset, theme = theme)), conditionMessage, "")
      expect_identical(said, character(), label = preset)
    }
  })
})
