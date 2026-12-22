button <- function() htmltools::tags$button("Run", id = "run")

# The text of every CSS operation the dependencies carry.
toolbar_css <- function(deps) {
  ops <- lapply(Filter(function(d) !is.null(d$meta[["hc-ops"]]), deps), function(d) {
    jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(d$meta[["hc-ops"]])), simplifyVector = FALSE)
  })
  paste(
    vapply(unlist(ops, recursive = FALSE), function(op) if (identical(op$op, "css")) op$text else "", ""),
    collapse = ""
  )
}

setting <- function(name) paste0("--", sub("^data-", "", tip_names()$attribute), "-buttons-", name)

describe("tip_toolbar()", {
  it("keeps the parts it is given and leaves the rest to be inherited", {
    got <- tip_toolbar(offset = -12, chip = TRUE, rounded = FALSE)
    expect_s3_class(got, "hc_toolbar")
    expect_identical(unclass(got), list(offset = -12L, chip = TRUE, rounded = FALSE))
    expect_length(tip_toolbar(), 0L)
    expect_identical(names(tip_toolbar(chip = FALSE)), "chip")
    expect_identical(names(tip_toolbar(icons = list(pin = htmltools::tags$b("*")))), "icons")
  })

  it("takes the offset from the engine's range, as a whole number of pixels", {
    # Written out on purpose, not read from the contract: the help page states it, so an engine copy that changes it must
    # fail here and bring the help page along.
    expect_identical(tip_toolbar(offset = -16)$offset, -16L)
    expect_identical(tip_toolbar(offset = 8)$offset, 8L)
    expect_error(tip_toolbar(offset = -17), "-16 to 8", class = "hc_error_style_range")
    expect_error(tip_toolbar(offset = 9), "-16 to 8", class = "hc_error_style_range")
    expect_error(tip_toolbar(offset = 2.5), class = "hc_error_style_range")
    expect_error(tip_toolbar(offset = "3"), class = "hc_error_argument")
    expect_error(tip_toolbar(offset = c(1, 2)), class = "hc_error_argument")
    for (bad in list(NA, NA_real_, Inf, -Inf, TRUE, NaN, list(1))) {
      expect_error(tip_toolbar(offset = bad), "offset", class = "hc_error_argument")
    }
  })

  it("takes chip and rounded as TRUE or FALSE", {
    for (bad in list("yes", 1, NA, c(TRUE, FALSE))) {
      expect_error(tip_toolbar(chip = bad), "chip", class = "hc_error_argument")
      expect_error(tip_toolbar(rounded = bad), "rounded", class = "hc_error_argument")
    }
  })

  it("refuses an argument it does not have, naming the ones it has", {
    expect_error(tip_toolbar(shape = "round"), "shape", class = "hc_error_style")
    expect_error(tip_toolbar(TRUE), "unnamed", class = "hc_error_style")
    expect_error(tip_toolbar(chip = TRUE, "x"), "offset", class = "hc_error_style")
  })

  it("says what it takes and where the range comes from", {
    expect_snapshot(error = TRUE, {
      tip_toolbar(offset = 20)
      tip_toolbar(chip = "yes")
      tip_toolbar(shape = "round")
      tip_style(toolbar = TRUE)
    })
  })

  it("prints as the call that makes it", {
    expect_identical(
      format(tip_toolbar(offset = 0, chip = FALSE, rounded = TRUE)),
      "tip_toolbar(offset = 0, chip = FALSE, rounded = TRUE)"
    )
    expect_identical(format(tip_toolbar()), "tip_toolbar()")
    expect_output(print(tip_toolbar(chip = TRUE)), "tip_toolbar(chip = TRUE)", fixed = TRUE)
    printed <- format(tip_toolbar(icons = list(pin = htmltools::tags$b("*"))))
    expect_match(printed, "tip_toolbar(icons = list(pin = htmltools::HTML(", fixed = TRUE)
  })
})

describe("tip_style(toolbar = )", {
  it("takes a tip_toolbar() and nothing else", {
    style <- tip_style("modern", toolbar = tip_toolbar(offset = -12, chip = TRUE, rounded = TRUE))
    expect_identical(style$buttons, list(offset = -12L, chip = TRUE, rounded = TRUE))
    expect_null(style$icons)
    expect_error(tip_style(toolbar = TRUE), class = "hc_error_style_toolbar")
    expect_error(tip_style(toolbar = list(chip = TRUE)), "tip_toolbar", class = "hc_error_style_toolbar")
    expect_error(tip_style(chip = TRUE), "chip", class = "hc_error_style")
  })

  it("is the same as the toolbar alone as a style", {
    toolbar <- tip_toolbar(offset = 0, rounded = TRUE)
    expect_identical(tip_as_style(toolbar), tip_style(toolbar = toolbar))
    tag <- function(style) as.character(tip_on(button(), "Words", style = style))
    expect_identical(tag(toolbar), tag(tip_style(toolbar = toolbar)))
    expect_identical(
      toolbar_css(use_hovercraft(style = toolbar)),
      toolbar_css(use_hovercraft(style = tip_style(toolbar = toolbar)))
    )
  })

  it("prints its toolbar as a call that gives it again", {
    style <- tip_style("sober", toolbar = tip_toolbar(offset = 5, chip = TRUE))
    expect_identical(format(style), "tip_style(\"sober\", toolbar = tip_toolbar(offset = 5, chip = TRUE))")
    expect_identical(eval(parse(text = format(style))), style)
  })

  it("takes the nearer part, one at a time, and merges the icons key by key", {
    star <- htmltools::tags$span("*", class = "star")
    far <- tip_style(toolbar = tip_toolbar(offset = 6, chip = TRUE, icons = list(pin = star, close = star)))
    near <- tip_style(toolbar = tip_toolbar(chip = FALSE, rounded = TRUE, icons = list(pin = htmltools::tags$i("+"))))
    over <- tip_style_over(near, far)
    expect_identical(over$buttons, list(offset = 6L, chip = FALSE, rounded = TRUE))
    expect_identical(over$icons$html$pin, "<i>+</i>")
    expect_identical(over$icons$html$close, "<span class=\"star\">*</span>")
    expect_identical(tip_style_over(near, tip_style("sober"))$buttons, near$buttons)
    expect_identical(tip_style_over(tip_style("sober"), far)$buttons, far$buttons)
    expect_null(tip_style_over(tip_style("sober"), tip_style("dense"))$buttons)
  })
})

describe("the toolbar as the engine's page and tag settings", {
  it("writes each part as the engine's own variable, in pixels, 1 or 0, and square or round", {
    css <- tip_size_css(tip_style(toolbar = tip_toolbar(offset = -12, chip = TRUE, rounded = TRUE)), "body")
    expect_match(css, paste0(setting("offset"), ": -12px;"), fixed = TRUE)
    expect_match(css, paste0(setting("chip"), ": 1;"), fixed = TRUE)
    expect_match(css, paste0(setting("shape"), ": round;"), fixed = TRUE)
    off <- tip_size_css(tip_style(toolbar = tip_toolbar(chip = FALSE, rounded = FALSE)), "body")
    expect_match(off, paste0(setting("chip"), ": 0;"), fixed = TRUE)
    expect_match(off, paste0(setting("shape"), ": square;"), fixed = TRUE)
    expect_no_match(off, setting("offset"), fixed = TRUE)
  })

  it("writes nothing for a toolbar that only has icons, or none", {
    expect_identical(
      tip_size_css(tip_style(toolbar = tip_toolbar(icons = list(pin = htmltools::tags$b("*")))), "body"),
      ""
    )
    expect_identical(tip_size_css(tip_style(), "body"), "")
  })

  it("goes on the page and on a tag, beside the other settings", {
    style <- tip_style("modern", gap = 9, toolbar = tip_toolbar(offset = 1, chip = FALSE))
    page <- toolbar_css(use_hovercraft(style = style))
    expect_match(page, paste0("body {"), fixed = TRUE)
    expect_match(page, paste0(setting("offset"), ": 1px;"), fixed = TRUE)
    expect_match(page, paste0(setting("chip"), ": 0;"), fixed = TRUE)
    tag <- tip_on(button(), "Words", style = style)
    on_tag <- toolbar_css(htmltools::findDependencies(tag))
    expect_match(on_tag, paste0(setting("offset"), ": 1px;"), fixed = TRUE)
    expect_match(on_tag, "gap: 9px;", fixed = TRUE)
    expect_match(as.character(tag), tip_theme_attribute(), fixed = TRUE)
  })

  it("gives a tag with only a toolbar its own marker, shared by two tags with the same one", {
    marker <- function(toolbar) {
      htmltools::tagGetAttribute(tip_on(button(), "Words", style = toolbar), tip_theme_attribute())
    }
    expect_identical(marker(tip_toolbar(chip = TRUE)), marker(tip_toolbar(chip = TRUE)))
    expect_false(identical(marker(tip_toolbar(chip = TRUE)), marker(tip_toolbar(chip = FALSE))))
    expect_null(htmltools::tagGetAttribute(
      tip_on(button(), "Words", style = tip_toolbar(icons = NULL)),
      tip_theme_attribute()
    ))
  })

  it("goes on the page from options(hovercraft.style = )", {
    withr::local_options(hovercraft.style = tip_toolbar(offset = 2, chip = TRUE))
    expect_match(
      toolbar_css(htmltools::findDependencies(tip_on(button(), "Words"))),
      paste0(setting("chip"), ": 1;"),
      fixed = TRUE
    )
  })

  it("reaches a table's rows and cells through the style they merge", {
    over <- tip_style_over(
      tip_style(toolbar = tip_toolbar(chip = FALSE)),
      tip_style("modern", toolbar = tip_toolbar(offset = 4))
    )
    css <- tip_size_css(over, "body")
    expect_match(css, paste0(setting("chip"), ": 0;"), fixed = TRUE)
    expect_match(css, paste0(setting("offset"), ": 4px;"), fixed = TRUE)
    expect_identical(over$preset, "modern")
  })
})
