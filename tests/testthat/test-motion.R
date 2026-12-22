css_of <- function(deps) paste(vapply(deps, function(dep) paste(dep$head %||% "", collapse = ""), ""), collapse = "")

# The attributes a tag with this style carries, as one string.
tag_html <- function(style) as.character(tip_on(htmltools::tags$button("Run"), "Words", style = style))

motion_attribute <- function() tip_motion_attribute()
join_attribute <- function() tip_attribute("join")

describe("tip_motion()", {
  it("takes each part from the engine's words, and leaves the rest to be inherited", {
    got <- tip_motion(enter = "rise", exit = "fade", speed = "slow", across = "glide", delay = 500)
    expect_s3_class(got, "hc_motion")
    expect_identical(
      unclass(got),
      list(enter = "rise", exit = "fade", speed = "slow", across = "glide", delay = 500L)
    )
    expect_length(tip_motion(), 0L)
    expect_identical(names(tip_motion(speed = "fast")), "speed")
  })

  it("refuses a word or a delay the engine does not take, with a classed error", {
    expect_error(tip_motion(enter = "unfold"), "rise", class = "hc_error_style_motion")
    expect_error(tip_motion(exit = "slide"), "mirror", class = "hc_error_style_motion")
    expect_error(tip_motion(speed = "quick"), "normal", class = "hc_error_style_motion")
    expect_error(tip_motion(across = "move"), "glide", class = "hc_error_style_motion")
    # Written out on purpose, not read from the contract: the help page states it, so an engine copy that changes it must
    # fail here and bring the help page along.
    expect_error(tip_motion(delay = 801), "800", class = "hc_error_style_range")
    expect_error(tip_motion(delay = 0.5), class = "hc_error_style_range")
    expect_error(tip_motion(enter = 1), class = "hc_error_argument")
    expect_error(tip_motion("rise"), "unnamed", class = "hc_error_style")
    expect_error(tip_motion(entr = "rise"), "entr", class = "hc_error_style")
  })

  it("prints as the call that makes it", {
    expect_identical(format(tip_motion(enter = "pop", delay = 0)), "tip_motion(enter = \"pop\", delay = 0)")
    expect_output(print(tip_motion(across = "glide")), "tip_motion(across = \"glide\")", fixed = TRUE)
  })
})

describe("tip_style(join =, motion =)", {
  it("reads a word for motion as tip_motion(enter =), and tip_motion() alone as a style", {
    expect_identical(tip_style(motion = "rise"), tip_style(motion = tip_motion(enter = "rise")))
    expect_identical(tip_as_style(tip_motion(enter = "rise")), tip_style(motion = "rise"))
    expect_identical(tag_html(tip_motion(speed = "fast")), tag_html(tip_style(motion = tip_motion(speed = "fast"))))
  })

  it("refuses a join the engine does not draw", {
    expect_error(tip_style(join = "stalk"), "leader", class = "hc_error_style_join")
    expect_error(tip_style(join = 1), class = "hc_error_argument")
  })

  it("writes fade, slide and none as the same CSS as before, and nothing else", {
    html <- tag_html(tip_style(motion = "slide"))
    expect_no_match(html, motion_attribute(), fixed = TRUE)
    css <- tip_size_css(tip_style(motion = "slide"), "body")
    expect_match(css, "tip-motion: slide;", fixed = TRUE)
  })

  it("writes what CSS cannot carry as an attribute of its own, with across as the engine's move", {
    style <- tip_style(motion = tip_motion(enter = "rise", exit = "fade", speed = "slow", across = "glide"))
    html <- tag_html(style)
    expect_match(html, motion_attribute(), fixed = TRUE)
    expect_identical(
      tip_motion_data(tip_style_moving(style)),
      list(enter = "rise", exit = "fade", speed = "slow", move = "glide")
    )
    # A word CSS does not know still overrides a motion set farther out in CSS.
    expect_match(tip_size_css(style, "body"), "tip-motion: initial;", fixed = TRUE)
  })

  it("writes a join as the engine's attribute, on a tag and on the page", {
    expect_match(tag_html(tip_style(join = "leader")), paste0(join_attribute(), "=\"leader\""), fixed = TRUE)
    page <- tip_style_page(tip_style(join = "curve", motion = tip_motion(across = "glide")))
    ops <- unlist(
      lapply(Filter(function(dep) !is.null(dep$meta[["hc-ops"]]), page), function(dep) {
        jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hc-ops"]])), simplifyVector = FALSE)
      }),
      recursive = FALSE
    )
    attributes <- Filter(function(op) identical(op$op, "page"), ops)[[1]]$attributes
    expect_identical(attributes[[join_attribute()]], "curve")
  })

  it("writes the delay as the engine's variable", {
    expect_match(tip_size_css(tip_style(motion = tip_motion(delay = 650)), "body"), "tip-delay: 650ms;", fixed = TRUE)
  })

  it("merges motion part by part, the nearer style winning", {
    far <- tip_style(join = "line", motion = tip_motion(enter = "pop", speed = "slow"))
    near <- tip_style(motion = tip_motion(speed = "fast", across = "glide"))
    got <- tip_style_over(near, far)
    expect_identical(got$join, "line")
    expect_identical(got$motion, "pop")
    expect_identical(got$moves, list(speed = "fast", across = "glide"))
  })

  it("prints join and motion", {
    expect_identical(format(tip_style(motion = "slide")), "tip_style(motion = \"slide\")")
    expect_identical(
      format(tip_style(join = "none", motion = tip_motion(enter = "pop", speed = "slow"))),
      "tip_style(join = \"none\", motion = tip_motion(enter = \"pop\", speed = \"slow\"))"
    )
  })
})

describe("a row's style merged into its table's", {
  skip_if_not_installed("DT")
  dark_on_dark <- function() {
    tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      style = tip_theme(mode = "light", base = tip_base(fill = "#0f172a", colour = "#ffffff")),
      rows = tip_spec("{{ a }}", style = tip_theme(mode = "light", base = tip_base(colour = "#111111"))),
      cells = list(b = tip_spec("{{ b }}", style = tip_theme(mode = "light", base = tip_base(colour = "#222222"))))
    )
  }

  it("has its contrast checked as merged, with one warning for each distinct failing check", {
    warnings <- list()
    withCallingHandlers(dark_on_dark(), hc_warning_contrast = function(w) {
      warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
    # The rows' text (#111111) and the cell's (#222222) each fail on the table's fill, and each is said.
    expect_length(warnings, 2L)
    messages <- vapply(warnings, conditionMessage, "")
    expect_true(all(grepl("#0f172a", messages, fixed = TRUE)))
    expect_true(any(grepl("#111111", messages, fixed = TRUE)))
    expect_true(any(grepl("#222222", messages, fixed = TRUE)))
  })

  it("measures a row's theme against the table's preset", {
    expect_warning(
      tip_table(
        DT::datatable(data.frame(a = 1:2)),
        style = "dense",
        rows = tip_spec("{{ a }}", style = tip_theme(mode = "light", base = tip_base(colour = "#f0f0f0")))
      ),
      "#fbfaf4",
      class = "hc_warning_contrast"
    )
  })
})
