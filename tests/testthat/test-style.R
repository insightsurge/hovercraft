skip_if_not_installed("withr")
quiet <- function(code) suppressWarnings(code)
navy <- function() tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff"))
button <- function() htmltools::tags$button("Run")
attr_of <- function(tag, name) htmltools::tagGetAttribute(tag, name)

describe("tip_presets()", {
  got <- tip_presets()

  it("lists every preset the engine's contract names, with a label and one sentence", {
    expect_s3_class(got, "data.frame")
    expect_identical(names(got), c("name", "label", "about", "shape", "intensity"))
    expect_identical(got$name, unlist(jsonlite::read_json(engine_path("tip.json"))$presets))
    expect_true(all(nzchar(got$label)))
    expect_true(all(nzchar(got$about)))
  })

  it("reads the label and the sentence from each preset's own file", {
    sober <- jsonlite::read_json(engine_path("presets", "sober.json"))
    row <- got[got$name == "sober", ]
    expect_identical(row$label, sober$label)
    expect_identical(row$about, sober$about)
  })

  it("adds the shape and the intensity of each preset's own shape size", {
    expect_true(all(c("shape", "intensity") %in% names(got)))
    expect_type(got$shape, "character")
    expect_type(got$intensity, "double")
    expect_true(all(got$shape %in% shape_names()))
    files <- lapply(got$name, preset_file)
    expect_identical(got$shape, vapply(files, preset_shape, ""))
    expect_identical(got$intensity, vapply(files, preset_intensity, 0))
  })

  it("shows the engine's default shape for a preset with none, and R's word for block", {
    expect_identical(got$shape[got$name == "sober"], shape_r_name(size_field("shape")$default))
    expect_identical(got$shape[got$name == "swiss"], "offset")
  })

  it("gives card an NA intensity and a preset with no size of its own 0", {
    expect_true(all(is.na(got$intensity[got$shape == "card"])))
    expect_identical(got$intensity[got$name == "terminal"], NA_real_)
    expect_identical(got$intensity[got$name == "hud"], 0)
    expect_identical(got$intensity[got$name == "swiss"], 0)
  })
})

describe("tip_style()", {
  it("holds nothing when it is given nothing, so it inherits everything", {
    got <- tip_style()
    expect_s3_class(got, "hc_style")
    expect_null(got$preset)
    expect_null(got$theme)
    expect_null(got$class)
  })

  it("takes a preset name from the engine's list, and none", {
    expect_identical(tip_style("modern")$preset, "modern")
    expect_identical(tip_style(tip_presets()$name[[1]])$preset, tip_presets()$name[[1]])
    expect_identical(tip_style("none")$preset, "none")
  })

  it("stops on a name that is not a preset, and names the close one", {
    expect_error(tip_style("sobre"), class = "hc_error_style")
    expect_error(tip_style("sobre"), "sober")
    expect_error(tip_style(3), class = "hc_error_argument")
    expect_error(tip_style(c("sober", "dense")), class = "hc_error_argument")
  })

  it("stops on a string that looks like CSS, with a class that is also a style error", {
    for (text in c("color: red", "color:red", "a;b", "sober; dense")) {
      expect_error(tip_style(text), class = "hc_error_style_css")
    }
    err <- rlang::catch_cnd(tip_style("color: red"))
    expect_true(all(c("hc_error_style_css", "hc_error_style", "hc_error") %in% class(err)))
  })

  it("makes a misspelt argument an error", {
    expect_error(tip_style("sober", themee = navy()), class = "hc_error_style")
    expect_error(tip_style("sober", "dense"), class = "hc_error_style")
  })

  it("reads a theme in every form tip_theme() accepts", {
    expect_s3_class(tip_style(theme = navy())$theme, "hc_tip_theme")
    expect_identical(quiet(tip_style(theme = list(bg = "#1b3a6b", text = "#ffffff")))$theme$light$bg, "#1b3a6b")
    expect_identical(tip_style(theme = list("--hc-tip-radius" = "8px"))$theme$tokens[[1]], "8px")
    expect_error(tip_style(theme = 3), class = "hc_error_theme")
  })

  it("reads a bslib theme", {
    skip_if_not_installed("bslib")
    expect_s3_class(quiet(tip_style(theme = bslib::bs_theme(version = 5))$theme), "hc_tip_theme")
  })
  # The two fills differ: bslib's default tip is #f8f8f8 in light mode; "modern" is #FFFFFF, and "dense" is #FBFAF4
  # with a #E6F4F1 code background (inst/engine/presets/). Ratios, from the WCAG formula: #767676 is 4.28:1 on #f8f8f8
  # and 4.54:1 on #FFFFFF; #707070 is 4.66:1 on #f8f8f8, 4.74:1 on #FBFAF4 and 4.38:1 on #E6F4F1.
  it("measures a theme given with a preset against the preset's fill, not bslib's default", {
    words <- function(ink) substitute(tip_theme(light = list(text = ink), mode = "light"), list(ink = ink))
    expect_warning(eval(words("#767676")), "#f8f8f8", class = "hc_warning_contrast")
    expect_warning(tip_style(theme = eval(words("#767676"))), "#f8f8f8", class = "hc_warning_contrast")
    # On modern's fill the words pass; only the code background the engine mixes from them, 12% of #767676 over
    # #FFFFFF (#efefef), is below 4.5:1, and it is mixed over the preset's fill, not bslib's.
    expect_warning(
      got <- tip_style("modern", theme = eval(words("#767676"))),
      "code background `#efefef`",
      class = "hc_warning_contrast"
    )
    expect_identical(got$theme$light$text, "#767676")
    expect_identical(got$preset, "modern")
  })

  it("measures the preset's code background when the theme gives none", {
    said <- function(code) {
      got <- character()
      withCallingHandlers(code, hc_warning_contrast = function(w) {
        got <<- c(got, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
      got
    }
    # With no preset there is no code background to give: the engine mixes 12% of the words over bslib's #f8f8f8
    # (#e8e8e8), and its quiet words fail too (#707070 is 4.66:1 on #f8f8f8, but 3.08:1 once mixed 78% over it).
    alone <- said(tip_theme(light = list(text = "#707070"), mode = "light"))
    expect_match(alone, "code background `#e8e8e8`", all = FALSE, fixed = TRUE)
    expect_match(alone, "quiet words", all = FALSE, fixed = TRUE)
    expect_no_match(alone, "code_bg", fixed = TRUE)
    dense <- said(tip_style("dense", theme = tip_theme(light = list(text = "#707070"), mode = "light")))
    expect_match(dense, "code_bg `#e6f4f1`", all = FALSE, fixed = TRUE)
  })

  it("measures against bslib's default with the preset none, and warns once with a preset", {
    expect_warning(
      tip_style("none", theme = tip_theme(light = list(text = "#767676"), mode = "light")),
      "#f8f8f8",
      class = "hc_warning_contrast"
    )
    n <- 0L
    withCallingHandlers(
      tip_style("modern", theme = tip_theme(light = list(text = "#dddddd"), mode = "light")),
      hc_warning_contrast = function(w) {
        n <<- n + 1L
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(n, 1L)
  })
})

describe("tip_style(class =)", {
  it("takes NULL, an empty string, a vector or spaced text", {
    expect_null(tip_style()$class)
    expect_identical(tip_style(class = "")$class, "")
    expect_identical(tip_style(class = "wide")$class, "wide")
    expect_identical(tip_style(class = c("wide", "audit-tip"))$class, "wide audit-tip")
    expect_identical(tip_style(class = "wide   audit-tip")$class, "wide audit-tip")
    expect_identical(tip_style(class = c("a b", "b c"))$class, "a b c")
  })

  it("treats blank text as the empty string that clears an inherited class", {
    expect_identical(tip_style(class = "   ")$class, "")
    expect_identical(tip_style(class = c("", " "))$class, "")
  })

  it("takes the engine's own pattern, from tip.json", {
    pattern <- jsonlite::read_json(engine_path("tip.json"))$class$pattern
    expect_identical(pattern, engine_rules()$class$pattern)
    for (ok in c("a", "-a", "_a", "a1", "a-b_c", "A")) {
      expect_identical(tip_style(class = ok)$class, ok)
      expect_true(grepl(pattern, ok, perl = TRUE))
    }
    for (bad in c("1a", "a.b", "a!", "-1", "--", "a#b")) {
      expect_error(tip_style(class = bad), class = "hc_error_style")
    }
  })

  it("stops on a name that starts with the tip's own prefix", {
    prefix <- engine_names()$css
    expect_error(tip_style(class = paste0(prefix, "-x")), prefix, class = "hc_error_style")
    expect_error(tip_style(class = c("fine", prefix)), class = "hc_error_style")
    expect_identical(tip_style(class = "hc")$class, "hc") # only the reserved start is refused
  })

  it("stops on anything that is not text", {
    expect_error(tip_style(class = 1), class = "hc_error_argument")
    expect_error(tip_style(class = NA_character_), class = "hc_error_argument")
    expect_error(tip_style(class = character()), class = "hc_error_argument")
  })
})

describe("tip_style(motion =, gap =, max_width =, pin_width =, more_height =)", {
  fields <- function() jsonlite::read_json(engine_path("tip.json"))$presets_fields$fields
  with_arg <- function(arg, value) do.call(tip_style, stats::setNames(list(value), arg))

  it("holds nothing for them when they are left out, so a style inherits them", {
    got <- tip_style("sober")
    expect_null(got$motion)
    expect_null(got$gap)
    expect_null(got$max_width)
    expect_null(got$pin_width)
    expect_null(got$more_height)
  })

  it("keeps what it is given, the numbers as whole numbers", {
    got <- tip_style(motion = "slide", gap = 12, max_width = 280L, pin_width = 500, more_height = 480)
    expect_identical(got$motion, "slide")
    expect_identical(got$gap, 12L)
    expect_identical(got$max_width, 280L)
    expect_identical(got$pin_width, 500L)
    expect_identical(got$more_height, 480L)
  })

  it("takes both ends of each range the engine states in tip.json, and stops one step outside", {
    for (arg in c("gap", "max_width", "pin_width", "more_height")) {
      field <- fields()[[arg]]
      expect_identical(with_arg(arg, field$min)[[arg]], field$min)
      expect_identical(with_arg(arg, field$max)[[arg]], field$max)
      expect_error(with_arg(arg, field$min - 1), class = "hc_error_style_range")
      expect_error(with_arg(arg, field$max + 1), class = "hc_error_style_range")
    }
  })

  it("names the range, and the argument, in the error", {
    err <- rlang::catch_cnd(tip_style(gap = 30))
    expect_s3_class(err, "hc_error_style_range")
    expect_s3_class(err, "hc_error_style")
    expect_match(conditionMessage(err), "`gap`", fixed = TRUE)
    # Written out on purpose, not read from the contract: the help page states it, so an engine copy that changes it must
    # fail here and bring the help page along.
    expect_match(conditionMessage(err), "0 to 24", fixed = TRUE)
    expect_match(conditionMessage(rlang::catch_cnd(tip_style(max_width = 100))), "160 to 640", fixed = TRUE)
    expect_match(conditionMessage(rlang::catch_cnd(tip_style(pin_width = 900))), "240 to 720", fixed = TRUE)
    expect_match(conditionMessage(rlang::catch_cnd(tip_style(more_height = 100))), "120 to 960", fixed = TRUE)
  })

  it("stops on a fraction, and on what is not one number", {
    expect_error(tip_style(gap = 2.5), class = "hc_error_style_range")
    for (bad in list("a", c(1, 2), NA_real_, Inf, TRUE, list(1))) {
      expect_error(tip_style(gap = bad), class = "hc_error_argument")
    }
  })

  it("takes the engine's motion words, and names the close one for a misspelt word", {
    for (word in unlist(fields()$motion$values)) {
      expect_identical(tip_style(motion = word)$motion, word)
    }
    expect_error(tip_style(motion = "slid"), class = "hc_error_style_motion")
    expect_error(tip_style(motion = "slid"), "slide")
    expect_error(tip_style(motion = "Fade"), class = "hc_error_style")
    expect_error(tip_style(motion = c("fade", "none")), class = "hc_error_argument")
    expect_error(tip_style(motion = 1), class = "hc_error_argument")
  })

  it("has no delay: the engine reads one only from a preset's own file, so it is a misspelt argument", {
    expect_error(tip_style(delay = 300), class = "hc_error_style")
    expect_error(tip_style(delay = 300), "delay")
  })
})

describe("size and motion settings merged part by part", {
  it("takes each setting from the nearer style, and the rest from the farther", {
    near <- tip_style(gap = 2, class = "near")
    far <- tip_style("sober", motion = "slide", gap = 20, max_width = 300, pin_width = 400, more_height = 500)
    got <- style_over(near, far)
    expect_identical(got$gap, 2L)
    expect_identical(got$motion, "slide")
    expect_identical(got$max_width, 300L)
    expect_identical(got$pin_width, 400L)
    expect_identical(got$more_height, 500L)
    expect_identical(style_over(tip_style(more_height = 200), far)$more_height, 200L)
    expect_identical(got$preset, "sober")
    expect_identical(got$class, "near")
  })
})

describe("as_style()", {
  it("passes NULL and a style through", {
    expect_null(as_style(NULL))
    style <- tip_style("sober")
    expect_identical(as_style(style), style)
  })

  it("reads a preset name, and none", {
    expect_identical(as_style("dense")$preset, "dense")
    expect_identical(as_style("none")$preset, "none")
    expect_null(as_style("dense")$theme)
  })

  it("reads one part of a style as tip_style(<part>)", {
    theme <- navy()
    got <- as_style(theme)
    expect_s3_class(got, "hc_style")
    expect_identical(got$theme, theme)
    expect_null(got$preset)
    expect_identical(as_style(theme), tip_style(theme = theme))
  })

  it("reads a bslib theme as a theme part", {
    skip_if_not_installed("bslib")
    got <- quiet(as_style(bslib::bs_theme(version = 5)))
    expect_s3_class(got$theme, "hc_tip_theme")
    expect_null(got$preset)
  })

  it("stops on a bare list and points to tip_theme() and tip_style(theme =)", {
    expect_error(as_style(list(bg = "red")), "tip_theme", class = "hc_error_style")
    expect_error(as_style(list("--a" = "1px")), "theme = list", class = "hc_error_style")
    expect_error(as_style(list()), class = "hc_error_style")
  })

  it("stops on a string that looks like CSS, naming the argument", {
    err <- rlang::catch_cnd(as_style("color: red"))
    expect_s3_class(err, "hc_error_style_css")
    expect_match(conditionMessage(err), "`style`", fixed = TRUE)
    expect_error(as_style("color: red", "other"), "`other`", fixed = TRUE)
    expect_error(as_style("font-size: 12px; color: red"), class = "hc_error_style_css")
  })

  it("stops on a name that is not a preset, and on anything else", {
    expect_error(as_style("nope"), class = "hc_error_style")
    expect_error(as_style(c("sober", "dense")), class = "hc_error_argument")
    expect_error(as_style(NA_character_), class = "hc_error_argument")
    expect_error(as_style(3), class = "hc_error_style")
    expect_error(as_style(TRUE), class = "hc_error_style")
    expect_error(as_style(htmltools::tags$b("x")), class = "hc_error_style")
  })
})

describe("printing a style", {
  it("shows a call that makes it again", {
    expect_identical(format(tip_style()), "tip_style()")
    expect_identical(format(tip_style("sober")), "tip_style(\"sober\")")
    expect_identical(format(tip_style(class = "")), "tip_style(class = \"\")")
    expect_identical(
      format(tip_style("dense", theme = tip_theme(light = list(radius = 6)), class = c("a", "b"))),
      "tip_style(\"dense\", theme = tip_theme(light = list(radius = \"6px\")), class = \"a b\")"
    )
    expect_identical(
      format(tip_style("sober", motion = "slide", gap = 12, max_width = 280, pin_width = 500, more_height = 480)),
      "tip_style(\"sober\", motion = \"slide\", gap = 12, max_width = 280, pin_width = 500, more_height = 480)"
    )
    expect_identical(format(tip_style(gap = 0)), "tip_style(gap = 0)")
    expect_output(returned <- print(tip_style("sober")), "tip_style(\"sober\")", fixed = TRUE)
    expect_s3_class(returned, "hc_style")
  })
})

describe("the page's style, from use_hovercraft(style =)", {
  it("is the engine and the runtime alone for NULL and for a style that sets nothing", {
    for (style in list(NULL, tip_style())) {
      deps <- use_hovercraft(style = style)
      expect_identical(vapply(deps, function(d) d$name, ""), c("hovercraft", "hc-runtime"))
    }
    expect_null(style_page_dependency(tip_style()))
  })

  it("writes the page preset as the engine's attribute on the page, as data the runtime script reads", {
    deps <- use_hovercraft(style = "lively")
    expect_length(deps, 3L)
    expect_identical(deps[[2]]$name, "hc-style")
    expect_identical(deps[[3]]$name, "hc-runtime")
    expect_match(dep_ops(deps[[2]]), "\"op\":\"page\"", fixed = TRUE)
    expect_match(dep_ops(deps[[2]]), sprintf("\"%s\":\"lively\"", engine_attribute("preset")), fixed = TRUE)
    expect_null(deps[[2]]$stylesheet)
    expect_null(deps[[2]]$head)
    expect_identical(dep_css(deps[[2]]), "")
  })

  it("writes the page class the same way, and an empty class as the empty string", {
    deps <- use_hovercraft(style = tip_style(class = "wide audit-tip"))
    expect_match(dep_ops(deps[[2]]), sprintf("\"%s\":\"wide audit-tip\"", engine_attribute("class")), fixed = TRUE)
    expect_no_match(dep_ops(deps[[2]]), engine_attribute("preset"), fixed = TRUE)
    cleared <- use_hovercraft(style = tip_style(class = ""))
    expect_match(dep_ops(cleared[[2]]), sprintf("\"%s\":\"\"", engine_attribute("class")), fixed = TRUE)
  })

  it("writes the theme as CSS on body and the preset as an attribute, in one dependency", {
    deps <- use_hovercraft(style = tip_style("sober", theme = navy()))
    expect_length(deps, 3L)
    expect_match(dep_css(deps[[2]]), "^body \\{")
    expect_match(dep_css(deps[[2]]), "--hc-tip-bg: #1b3a6b;", fixed = TRUE)
    expect_match(dep_ops(deps[[2]]), "\"sober\"", fixed = TRUE)
    expect_no_match(dep_css(deps[[2]]), ":root {", fixed = TRUE)
  })

  it("writes the size and motion settings as the engine's variables on body, with no operation", {
    deps <- use_hovercraft(
      style = tip_style(motion = "slide", gap = 12, max_width = 280, pin_width = 500, more_height = 480)
    )
    expect_length(deps, 3L)
    expect_match(dep_css(deps[[2]]), "^body \\{")
    expect_match(dep_css(deps[[2]]), "--hc-tip-motion: slide;", fixed = TRUE)
    expect_match(dep_css(deps[[2]]), "--hc-tip-gap: 12px;", fixed = TRUE)
    expect_match(dep_css(deps[[2]]), "--hc-tip-max-width: 280px;", fixed = TRUE)
    expect_match(dep_css(deps[[2]]), "--hc-tip-pin-width: 500px;", fixed = TRUE)
    expect_match(dep_css(deps[[2]]), "--hc-tip-more-max-height: 480px;", fixed = TRUE)
    expect_no_match(dep_ops(deps[[2]]), "\"op\":\"page\"", fixed = TRUE)
  })

  it("writes only the settings that were given, next to a theme and a preset", {
    deps <- use_hovercraft(style = tip_style("sober", theme = navy(), gap = 0))
    expect_match(dep_css(deps[[2]]), "--hc-tip-bg: #1b3a6b;", fixed = TRUE)
    expect_match(dep_css(deps[[2]]), "--hc-tip-gap: 0px;", fixed = TRUE)
    expect_no_match(dep_css(deps[[2]]), "motion", fixed = TRUE)
    expect_no_match(dep_css(deps[[2]]), "max-width", fixed = TRUE)
    expect_match(dep_ops(deps[[2]]), "\"sober\"", fixed = TRUE)
  })

  it("writes a theme alone with no operation", {
    deps <- use_hovercraft(style = navy())
    expect_no_match(dep_ops(deps[[2]]), "\"op\":\"page\"", fixed = TRUE)
  })

  it("keeps the style when tip_on() adds the plain engine dependency, in either order", {
    page <- use_hovercraft(style = "sober")
    tag <- tip_on(button(), "t")
    names_of <- function(deps) vapply(htmltools::resolveDependencies(deps), function(d) d$name, "")
    wanted <- c("hovercraft", "hc-style", "hc-runtime")
    expect_setequal(names_of(c(htmltools::findDependencies(tag), page)), wanted)
    expect_setequal(names_of(c(page, htmltools::findDependencies(tag))), wanted)
    expect_length(names_of(c(page, htmltools::findDependencies(tag))), 3L)
  })

  it("stops on CSS and on a bare list, as style = does everywhere", {
    expect_error(use_hovercraft(style = "color: red"), class = "hc_error_style_css")
    expect_error(use_hovercraft(style = list(bg = "red")), class = "hc_error_style")
  })
})

describe("tip_on(style =)", {
  it("writes nothing for NULL, and a style that holds nothing", {
    plain <- tip_on(button(), "t")
    expect_identical(tip_on(button(), "t", style = NULL), plain)
    expect_identical(tip_on(button(), "t", style = tip_style()), plain)
  })

  it("writes a preset name as the engine's preset attribute", {
    tag <- tip_on(button(), "t", style = "dense")
    expect_identical(attr_of(tag, engine_attribute("preset")), "dense")
    expect_null(attr_of(tag, engine_attribute("class")))
    expect_null(attr_of(tag, theme_attribute()))
    expect_identical(attr_of(tip_on(button(), "t", style = "none"), engine_attribute("preset")), "none")
  })

  it("writes a class, and an empty class so a tag can clear one", {
    tag <- tip_on(button(), "t", style = tip_style(class = c("wide", "audit-tip")))
    expect_identical(attr_of(tag, engine_attribute("class")), "wide audit-tip")
    cleared <- tip_on(button(), "t", style = tip_style(class = ""))
    expect_identical(attr_of(cleared, engine_attribute("class")), "")
    expect_match(as.character(cleared), sprintf("%s=\"\"", engine_attribute("class")), fixed = TRUE)
  })

  it("gives a tag's theme a marker and a dependency of its own, named by the theme", {
    tag <- tip_on(button(), "t", style = navy())
    hash <- attr_of(tag, theme_attribute())
    expect_match(hash, "^[0-9a-f]{12}$")
    deps <- htmltools::findDependencies(tag)
    expect_identical(
      vapply(deps, function(d) d$name, ""),
      c("hovercraft", paste0("hc-theme-", hash), "hc-runtime")
    )
    css <- dep_css(deps[[2]])
    expect_match(css, sprintf("[%s=\"%s\"] {", theme_attribute(), hash), fixed = TRUE)
    expect_match(css, "--hc-tip-bg: #1b3a6b;", fixed = TRUE)
    expect_no_match(css, "body", fixed = TRUE)
    expect_null(attr_of(tag, engine_attribute("preset")))
  })

  it("shares one dependency between tags with the same theme, and gives another theme its own", {
    one <- tip_on(button(), "t", style = navy())
    two <- tip_on(button(), "u", style = tip_style(theme = navy()))
    other <- tip_on(button(), "v", style = tip_theme(light = list(bg = "#222222", text = "#ffffff")))
    expect_identical(attr_of(one, theme_attribute()), attr_of(two, theme_attribute()))
    expect_false(identical(attr_of(one, theme_attribute()), attr_of(other, theme_attribute())))
    deps <- htmltools::resolveDependencies(htmltools::findDependencies(list(one, two, other)))
    expect_length(deps, 4L)
  })

  it("marks what the tag's rule sets, so the engine counts it beside the tag's own preset (#404)", {
    set <- function(tag) attr_of(tag, engine_attribute("set"))
    tag <- quiet(tip_on(button(), "t", style = tip_style("hud", gap = 20, motion = "fade", theme = navy())))
    expect_setequal(strsplit(set(tag), " ", fixed = TRUE)[[1]], c("gap", "motion", "bg", "ink"))
    expect_null(set(tip_on(button(), "t", style = "hud")))
    # A tip made again drops the old marker with the old look.
    expect_null(set(tip_on(tag, "t", style = "sober")))
  })

  it("writes the preset, theme and class of a tip_style() together", {
    # White words on editorial's own code background, which navy() leaves to the preset: 1.20:1.
    expect_warning(
      style <- tip_style("editorial", theme = navy(), class = "wide"),
      "code_bg",
      class = "hc_warning_contrast"
    )
    tag <- tip_on(button(), "t", style = style)
    expect_identical(attr_of(tag, engine_attribute("preset")), "editorial")
    expect_identical(attr_of(tag, engine_attribute("class")), "wide")
    expect_match(attr_of(tag, theme_attribute()), "^[0-9a-f]{12}$")
  })

  it("writes the size and motion settings under a marker of the tag, in a dependency named by them", {
    tag <- tip_on(button(), "t", style = tip_style(motion = "none", gap = 2, max_width = 200, pin_width = 300))
    hash <- attr_of(tag, theme_attribute())
    expect_match(hash, "^[0-9a-f]{12}$")
    deps <- htmltools::findDependencies(tag)
    expect_identical(
      vapply(deps, function(d) d$name, ""),
      c("hovercraft", paste0("hc-theme-", hash), "hc-runtime")
    )
    css <- dep_css(deps[[2]])
    expect_match(css, sprintf("[%s=\"%s\"] {", theme_attribute(), hash), fixed = TRUE)
    expect_match(css, "--hc-tip-motion: none;", fixed = TRUE)
    expect_match(css, "--hc-tip-gap: 2px;", fixed = TRUE)
    expect_match(css, "--hc-tip-max-width: 200px;", fixed = TRUE)
    expect_match(css, "--hc-tip-pin-width: 300px;", fixed = TRUE)
    expect_no_match(css, "body", fixed = TRUE)
  })

  it("writes the height of the long form on a tag, and changes no marker of a style without it (#432)", {
    tag <- tip_on(button(), "t", more = "Long", style = tip_style(more_height = 480))
    expect_identical(attr_of(tag, engine_attribute("set")), "more-max-height")
    css <- paste(vapply(htmltools::findDependencies(tag), dep_css, ""), collapse = "\n")
    expect_match(css, "--hc-tip-more-max-height: 480px;", fixed = TRUE)
    # The marker names a hash of the style's parts: a part left out is not among them.
    parts <- list(theme = NULL, size = unclass(tip_style(gap = 2))[c("motion", "gap", "max_width", "pin_width")])
    expect_identical(
      attr_of(tip_on(button(), "t", style = tip_style(gap = 2)), theme_attribute()),
      short_hash(parts)
    )
  })

  it("writes only the settings the tag sets, so the page's others still apply", {
    tag <- tip_on(button(), "t", style = tip_style(gap = 2))
    css <- dep_css(htmltools::findDependencies(tag)[[2]])
    expect_match(css, "--hc-tip-gap: 2px;", fixed = TRUE)
    expect_no_match(css, "motion", fixed = TRUE)
  })

  it("shares a dependency between tags with the same settings, and not with other ones", {
    one <- tip_on(button(), "t", style = tip_style(gap = 2, motion = "fade"))
    two <- tip_on(button(), "u", style = tip_style(motion = "fade", gap = 2))
    other <- tip_on(button(), "v", style = tip_style(gap = 3, motion = "fade"))
    expect_identical(attr_of(one, theme_attribute()), attr_of(two, theme_attribute()))
    expect_false(identical(attr_of(one, theme_attribute()), attr_of(other, theme_attribute())))
  })

  it("puts a theme and the settings of one tip_style() under one marker and one dependency", {
    tag <- tip_on(button(), "t", style = tip_style(theme = navy(), gap = 2))
    deps <- htmltools::findDependencies(tag)
    expect_length(deps, 3L)
    expect_match(dep_css(deps[[2]]), "--hc-tip-bg: #1b3a6b;", fixed = TRUE)
    expect_match(dep_css(deps[[2]]), "--hc-tip-gap: 2px;", fixed = TRUE)
    expect_false(
      identical(
        attr_of(tag, theme_attribute()),
        attr_of(tip_on(button(), "t", style = navy()), theme_attribute())
      )
    )
  })

  it("replaces the settings of an earlier tip, and writes no marker for none", {
    first <- tip_on(button(), "t", style = tip_style(gap = 2))
    expect_null(attr_of(tip_on(first, "u"), theme_attribute()))
    expect_identical(sum(names(tip_on(first, "u", style = tip_style(gap = 4))$attribs) == theme_attribute()), 1L)
  })

  it("writes no theme marker for a theme that sets nothing", {
    tag <- tip_on(button(), "t", style = tip_style("sober", theme = tip_theme()))
    expect_null(attr_of(tag, theme_attribute()))
    # The engine and the runtime only: no dependency of a theme.
    expect_identical(
      vapply(htmltools::findDependencies(tag), function(d) d$name, ""),
      c("hovercraft", "hc-runtime")
    )
  })

  it("replaces the look of an earlier tip, and never joins two values in one attribute", {
    first <- tip_on(button(), "t", style = tip_style("sober", theme = navy(), class = "wide"))
    again <- tip_on(first, "u", style = "dense")
    expect_identical(attr_of(again, engine_attribute("preset")), "dense")
    expect_null(attr_of(again, engine_attribute("class")))
    expect_null(attr_of(again, theme_attribute()))
    bare <- tip_on(first, "u")
    expect_null(attr_of(bare, engine_attribute("preset")))
    expect_identical(sum(names(again$attribs) == engine_attribute("preset")), 1L)
  })

  it("stops on CSS, a bare list and a bad preset, before it looks at the text", {
    expect_error(tip_on(button(), "t", style = "color: red"), class = "hc_error_style_css")
    expect_error(tip_on(button(), "t", style = list(bg = "red")), class = "hc_error_style")
    expect_error(tip_on(button(), "t", style = "nope"), class = "hc_error_style")
    expect_error(tip_on(button(), "", style = "color: red"), class = "hc_error_style_css")
  })

  it("leaves a tag with no tip as it was, whatever the style", {
    tag <- button()
    expect_identical(tip_on(tag, NA, style = "sober"), tag)
  })

  it("takes a bslib theme as a theme part", {
    skip_if_not_installed("bslib")
    tag <- quiet(tip_on(button(), "t", style = bslib::bs_theme(version = 5)))
    expect_match(attr_of(tag, theme_attribute()), "^[0-9a-f]{12}$")
  })
})

describe("options(hovercraft.style =), the style of every page with no UI call", {
  dep_names <- function(deps) vapply(deps, function(d) d$name, "")
  tag_deps <- function(tag) htmltools::htmlDependencies(tag)
  option_dep <- function(deps) deps[[match("hc-style-option", dep_names(deps))]]

  it("adds nothing while it is unset", {
    withr::local_options(hovercraft.style = NULL)
    expect_false("hc-style-option" %in% dep_names(tag_deps(tip_on(button(), "t"))))
    expect_identical(dep_names(use_hovercraft()), c("hovercraft", "hc-runtime"))
  })

  it("is read when tip_on() builds a tag, in every form style = takes, written on body", {
    withr::local_options(hovercraft.style = "sober")
    dep <- option_dep(tag_deps(tip_on(button(), "t")))
    expect_match(dep_ops(dep), sprintf("\"%s\":\"sober\"", engine_attribute("preset")), fixed = TRUE)
    withr::local_options(hovercraft.style = navy())
    css <- dep_css(option_dep(tag_deps(tip_on(button(), "t"))))
    expect_match(css, "\nbody \\{")
    expect_match(css, "--hc-tip-bg: #1b3a6b;", fixed = TRUE)
    expect_no_match(css, ":root", fixed = TRUE)
    withr::local_options(hovercraft.style = tip_style("dense", class = "wide"))
    ops <- dep_ops(option_dep(tag_deps(tip_on(button(), "t"))))
    expect_match(ops, "\"dense\"", fixed = TRUE)
    expect_match(ops, "\"wide\"", fixed = TRUE)
    withr::local_options(hovercraft.style = tip_style(theme = list("--hc-tip-radius" = "8px")))
    expect_match(dep_css(option_dep(tag_deps(tip_on(button(), "t")))), "--hc-tip-radius: 8px;", fixed = TRUE)
  })

  it("comes before use_hovercraft()'s own style, so the page's call wins", {
    withr::local_options(hovercraft.style = "sober")
    deps <- dep_names(use_hovercraft(style = "lively"))
    expect_identical(deps, c("hovercraft", "hc-style-option", "hc-style", "hc-runtime"))
    page <- htmltools::tagList(use_hovercraft(style = "lively"), tip_on(button(), "t"))
    resolved <- dep_names(htmltools::resolveDependencies(htmltools::findDependencies(page)))
    expect_lt(match("hc-style-option", resolved), match("hc-style", resolved))
    page <- htmltools::tagList(tip_on(button(), "t"), use_hovercraft(style = "lively"))
    resolved <- dep_names(htmltools::resolveDependencies(htmltools::findDependencies(page)))
    expect_lt(match("hc-style-option", resolved), match("hc-style", resolved))
  })

  it("gives way to a preset the page gives, setting by setting, as the option's join does (#404)", {
    own <- function(deps) deps[[match("hc-style", dep_names(deps))]]
    # The engine's variable for the name, set to `initial` where the page's preset clears the option's value.
    initial <- function(name) paste0(variable(name), ": initial;")
    withr::local_options(
      hovercraft.style = tip_style(
        gap = 10,
        max_width = 400,
        pin_width = 500,
        more_height = 480,
        motion = tip_motion(enter = "slide", speed = "slow", delay = 100),
        toolbar = tip_toolbar(offset = -4, chip = TRUE, rounded = TRUE, icons = list(pin = htmltools::tags$span("*"))),
        theme = tip_theme(base = tip_base(radius = 12), code = tip_box(fill = c("#eeeeee", dark = "#222222")))
      )
    )
    page <- own(use_hovercraft(style = "sober"))
    css <- dep_css(page)
    for (name in c(
      "gap",
      "max-width",
      "pin-width",
      "more-max-height",
      "motion",
      "delay",
      "buttons-offset",
      "buttons-chip",
      "buttons-shape",
      "radius",
      "code-bg"
    )) {
      expect_match(css, initial(name), fixed = TRUE, info = name)
    }
    # The motion and the icons the engine takes as settings, from attributes on the page's root, are taken off too.
    ops <- jsonlite::fromJSON(dep_ops(page), simplifyVector = FALSE)
    cleared <- Filter(function(op) identical(op$op, "page"), ops)[[1]]$clear
    expect_true(all(c(motion_attribute_name(), icons_attribute()) %in% unlist(cleared)))
    # What the page gives itself is kept.
    page <- own(use_hovercraft(style = tip_style("sober", gap = 4, motion = tip_motion(speed = "fast"))))
    expect_no_match(dep_css(page), initial("gap"), fixed = TRUE)
    expect_match(dep_css(page), "gap: 4px;", fixed = TRUE)
  })

  it("gives way to a preset the page gives with the badge's own colours too (#404)", {
    own <- function(deps) deps[[match("hc-style", dep_names(deps))]]
    reset <- function(name) paste0("--", engine_names()$prefix, "-", name, ": initial;")
    withr::local_options(hovercraft.style = tip_theme(badge = tip_box(fill = "#eeeeee", colour = "#111111")))
    css <- dep_css(own(use_hovercraft(style = "sober")))
    expect_match(css, reset("badge-own-bg"), fixed = TRUE)
    expect_match(css, reset("badge-own-ink"), fixed = TRUE)
    withr::local_options(hovercraft.style = tip_style(theme = list("--hc-badge-own-line" = "#cccccc")))
    expect_match(dep_css(own(use_hovercraft(style = "sober"))), reset("badge-own-line"), fixed = TRUE)
  })

  it("gives way to a preset the page gives with the pulse's speed and look too (#404)", {
    own <- function(deps) deps[[match("hc-style", dep_names(deps))]]
    cleared <- function() {
      ops <- jsonlite::fromJSON(dep_ops(own(use_hovercraft(style = "sober"))), simplifyVector = FALSE)
      unlist(Filter(function(op) identical(op$op, "page"), ops)[[1]]$clear)
    }
    withr::local_options(hovercraft.style = tip_motion(speed = "slow"))
    expect_true(pulse_speed_attribute() %in% cleared())
    withr::local_options(hovercraft.style = tip_style(pulse = "ring"))
    expect_true(pulse_look_attribute() %in% cleared())
  })

  it("reaches the templates and tables that carry the base dependencies", {
    withr::local_options(hovercraft.style = "sober")
    expect_true("hc-style-option" %in% dep_names(base_dependencies()))
  })

  it("puts the option's CSS in a cascade layer, so the page's own rules beat it whatever their selectors", {
    withr::local_options(hovercraft.style = navy())
    css <- dep_css(option_dep(tag_deps(tip_on(button(), "t"))))
    expect_match(css, "^@layer hc-style-option \\{\nbody \\{")
    expect_no_match(dep_css(use_hovercraft(style = navy())[[3]]), "@layer", fixed = TRUE)
  })

  it("forgets a value once the option is set back to NULL, so setting it again warns again", {
    skip_if_not_installed("bslib")
    low <- bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#dddddd")
    seen <- function() {
      n <- 0L
      withCallingHandlers(tip_on(button(), "t"), hc_warning_contrast = function(w) {
        n <<- n + 1L
        invokeRestart("muffleWarning")
      })
      n
    }
    withr::with_options(list(hovercraft.style = low), seen())
    withr::with_options(list(hovercraft.style = NULL), tip_on(button(), "t"))
    expect_gt(withr::with_options(list(hovercraft.style = low), seen()), 0L)
  })

  it("stops with a style error that names the option", {
    withr::local_options(hovercraft.style = 3)
    err <- expect_error(tip_on(button(), "t"), class = "hc_error_style")
    expect_match(conditionMessage(err), "hovercraft.style", fixed = TRUE)
    withr::local_options(hovercraft.style = "not_a_preset")
    expect_error(use_hovercraft(), "hovercraft.style", class = "hc_error_style")
  })

  # A bslib theme is read into roles, and measured, each time it is turned into a style; the option's is turned once.
  it("warns about contrast once for one value, not once for each tag", {
    skip_if_not_installed("bslib")
    # A tag built with the option unset forgets a value an earlier test left, so this one starts clean.
    withr::with_options(list(hovercraft.style = NULL), tip_on(button(), "t"))
    withr::local_options(hovercraft.style = bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#dddddd"))
    count <- function(code) {
      n <- 0L
      withCallingHandlers(code, hc_warning_contrast = function(w) {
        n <<- n + 1L
        invokeRestart("muffleWarning")
      })
      n
    }
    # The theme itself, read once: one warning for each pair of colours it gets wrong.
    once <- count(as_style(getOption("hovercraft.style")))
    expect_gt(once, 0L)
    expect_identical(
      count(
        for (i in 1:3) {
          tip_on(button(), "t")
        }
      ),
      once
    )
  })
})

describe("the size settings as CSS", {
  it("writes the whole-number settings in pixels, as the engine's variables", {
    css <- size_css(tip_style(gap = 12, max_width = 300, pin_width = 400), "body")
    prefix <- sub("^data-", "", engine_names()$attribute)
    for (line in c("gap: 12px;", "max-width: 300px;", "pin-width: 400px;")) {
      expect_match(css, paste0("--", prefix, "-", line), fixed = TRUE)
    }
    expect_identical(size_css(tip_style(), "body"), "")
  })
})
