tag_of <- function(...) tip_on(htmltools::tags$button("Run"), "Words", ...)
dep_names <- function(x) vapply(htmltools::findDependencies(x), function(d) d$name, "")

describe("tip_on(pulse =)", {
  it("is off unless asked for, and then marks the tag and brings the layer", {
    off <- tag_of()
    expect_no_match(as.character(off), tip_pulse_attribute(), fixed = TRUE)
    expect_false("hovercraft-pulse" %in% dep_names(off))
    on <- tag_of(pulse = TRUE)
    expect_match(as.character(on), paste0(tip_pulse_attribute(), "=\"true\""), fixed = TRUE)
    expect_true("hovercraft-pulse" %in% dep_names(on))
    expect_no_match(as.character(tag_of(pulse = FALSE)), tip_pulse_attribute(), fixed = TRUE)
  })

  it("takes one TRUE or FALSE, with a classed error that says so", {
    expect_error(tag_of(pulse = "yes"), class = "hovercraft_error_argument")
    expect_error(tag_of(pulse = c(TRUE, FALSE)), class = "hovercraft_error_argument")
  })

  it("is replaced, not kept, when a tag gets a second tip", {
    again <- tip_on(tag_of(pulse = TRUE), "New words")
    expect_no_match(as.character(again), tip_pulse_attribute(), fixed = TRUE)
  })
})

describe("tip_spec(pulse =) on a table", {
  skip_if_not_installed("DT")
  it("marks that target's tips, and only those", {
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      cells = list(a = tip_spec("{{ a }}", pulse = TRUE), b = tip_spec("{{ b }}")),
      id = "t"
    )
    expect_true("hovercraft-pulse" %in% dep_names(table))
    expect_error(tip_spec("x", pulse = "yes"), class = "hovercraft_error_argument")
    spec <- tip_spec("x", pulse = TRUE)
    expect_true(spec$pulse)
  })
})

describe("the pulse layer's files", {
  read <- function(file) paste(readLines(system.file("pulse", file, package = "hovercraft")), collapse = "\n")
  css <- read("pulse.css")
  it("glows in the accent colour, holds still under reduced motion and has a forced-colours outline", {
    expect_match(css, "@keyframes hovercraft-pulse-glow", fixed = TRUE)
    expect_match(css, "var(--hovercraft-tip-accent", fixed = TRUE)
    expect_match(css, "prefers-reduced-motion: reduce", fixed = TRUE)
    expect_match(css, "forced-colors: active", fixed = TRUE)
    expect_match(css, "outline: 2px solid Highlight", fixed = TRUE)
  })

  it("has the accent of each preset that has one, as the generator writes it", {
    squash <- function(x) gsub("[[:space:]]+", "", gsub(";}", "}", x, fixed = TRUE))
    expect_identical(squash(read("presets.css")), squash(tip_pulse_css()))
    expect_match(tip_pulse_css(), "--hc-pulse-light: #6d28d9", fixed = TRUE)
  })

  it("puts the pulse on the cells it is asked for, and only those", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      cells = list(a = tip_spec("{{ a }}", pulse = TRUE), b = tip_spec("{{ b }}")),
      id = "t"
    )
    json <- paste(deparse(table$x$options), collapse = " ")
    expect_equal(lengths(regmatches(json, gregexpr(tip_pulse_attribute(), json, fixed = TRUE))), 1L)
  })
})

describe("the pulse's look", {
  looks <- c("glow", "ring", "halo", "dot", "underline")
  look_attribute <- function() tip_pulse_look_attribute()

  it("is chosen by a word in tip_on(pulse =), which also turns the pulse on", {
    for (look in looks) {
      html <- as.character(tag_of(pulse = look))
      expect_match(html, paste0(tip_pulse_attribute(), "=\"true\""), fixed = TRUE)
      expect_match(html, paste0(look_attribute(), "=\"", look, "\""), fixed = TRUE)
    }
    expect_error(tag_of(pulse = "sonar"), "underline", class = "hovercraft_error_argument")
    expect_error(tag_of(pulse = c("ring", "dot")), class = "hovercraft_error_argument")
    expect_no_match(as.character(tag_of(pulse = TRUE)), look_attribute(), fixed = TRUE)
  })

  it("is chosen by tip_style(pulse =), which turns nothing on", {
    style <- tip_style(pulse = "ring")
    expect_identical(style$pulse, "ring")
    html <- as.character(tag_of(style = style))
    expect_match(html, paste0(look_attribute(), "=\"ring\""), fixed = TRUE)
    expect_no_match(html, paste0(tip_pulse_attribute(), "="), fixed = TRUE)
    expect_false("hovercraft-pulse" %in% dep_names(tag_of(style = style)))
    expect_error(tip_style(pulse = "sonar"), "underline", class = "hovercraft_error_style_pulse")
    expect_error(tip_style(pulse = TRUE), class = "hovercraft_error_style_pulse")
    expect_identical(format(style), "tip_style(pulse = \"ring\")")
  })

  it("takes the nearer value, and a word on the item over its tag's style", {
    got <- tip_style_over(tip_style(pulse = "dot"), tip_style(pulse = "ring"))
    expect_identical(got$pulse, "dot")
    expect_identical(tip_style_over(tip_style(class = "x"), tip_style(pulse = "ring"))$pulse, "ring")
    html <- as.character(tag_of(pulse = "dot", style = tip_style(pulse = "ring")))
    expect_match(html, paste0(look_attribute(), "=\"dot\""), fixed = TRUE)
    expect_no_match(html, paste0(look_attribute(), "=\"ring\""), fixed = TRUE)
  })

  it("reaches a page as the engine's page attribute, and a table's row as its own", {
    page <- tip_style_page(tip_style(pulse = "halo"))
    ops <- unlist(
      lapply(Filter(function(dep) !is.null(dep$meta[["hovercraft-ops"]]), page), function(dep) {
        jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hovercraft-ops"]])), simplifyVector = FALSE)
      }),
      recursive = FALSE
    )
    expect_identical(Filter(function(op) identical(op$op, "page"), ops)[[1]]$attributes[[look_attribute()]], "halo")
    expect_error(tip_spec("x", pulse = "sonar"), class = "hovercraft_error_argument")
    expect_identical(tip_spec("x", pulse = "dot")$pulse, "dot")
  })

  it("has rules for each look, with a reduced-motion and a forced-colours fallback", {
    css <- paste(readLines(system.file("pulse", "pulse.css", package = "hovercraft")), collapse = "\n")
    for (look in setdiff(looks, "glow")) {
      expect_match(css, paste0("data-hovercraft-pulse-shape=\"", look, "\""), fixed = TRUE, info = look)
    }
    expect_match(css, "@keyframes hovercraft-pulse-ring", fixed = TRUE)
    expect_match(css, "@keyframes hovercraft-pulse-halo", fixed = TRUE)
    expect_match(css, "@keyframes hovercraft-pulse-dot", fixed = TRUE)
    expect_match(css, "@keyframes hovercraft-pulse-underline", fixed = TRUE)
    expect_match(css, "forced-color-adjust: none", fixed = TRUE)
  })
})

describe("the pulse's look on tables, disabled controls and odd input", {
  skip_if_not_installed("DT")
  row_attrs <- function(spec, style = NULL) {
    table <- tip_table(DT::datatable(data.frame(a = 1:2)), rows = spec, style = style, id = "t")
    json <- paste(deparse(table$x), collapse = " ")
    json
  }

  it("keeps the look of the table's style and of the spec's own style on a row that glows", {
    look <- tip_pulse_look_attribute()
    expect_match(row_attrs(tip_spec("{{ a }}", pulse = TRUE), tip_style(pulse = "ring")), look, fixed = TRUE)
    expect_match(row_attrs(tip_spec("{{ a }}", pulse = TRUE, style = tip_style(pulse = "dot"))), look, fixed = TRUE)
    expect_match(row_attrs(tip_spec("{{ a }}", pulse = "halo")), "halo", fixed = TRUE)
    expect_no_match(row_attrs(tip_spec("{{ a }}", pulse = TRUE)), look, fixed = TRUE)
  })

  it("replaces the look on a disabled control's wrapper when the tag is given a new tip", {
    first <- tip_on(
      htmltools::tags$button("Run"),
      "t",
      pulse = TRUE,
      when_disabled = "x",
      style = tip_style(pulse = "dot")
    )
    again <- tip_on(first, "t2", pulse = TRUE, when_disabled = "y")
    expect_no_match(as.character(again), tip_pulse_look_attribute(), fixed = TRUE)
  })

  it("refuses a pulse look that is not one word, with the classed error", {
    for (bad in list(character(0), c("ring", "dot"), NA_character_, 1, "")) {
      expect_error(tip_style(pulse = bad), class = "hovercraft_error_style_pulse")
    }
  })

  it("falls back to the glow for a look word the layer does not know", {
    js <- paste(readLines(system.file("pulse", "pulse.js", package = "hovercraft")), collapse = "\n")
    expect_match(js, "LOOKS", fixed = TRUE)
  })
})

describe("a preset that carries a pulse look", {
  # A preset file of the engine's with a `pulse` key, as a temporary file in the folder the package reads presets from.
  files <- list(
    modern = list(pulse = "ring", light = list(accent = "#1d4ed8")),
    lively = list(pulse = "dot"),
    sober = list()
  )
  fake <- function(name) files[[name]]

  it("is read from the preset's JSON, and a preset with none, or with an unknown word, says nothing", {
    local_mocked_bindings(tip_preset_names = function() names(files), tip_preset_file = fake)
    expect_identical(tip_pulse_preset_looks(), list(modern = "ring", lively = "dot"))
    files$sober <- list(pulse = "sonar")
    expect_identical(tip_pulse_preset_looks(), list(modern = "ring", lively = "dot"))
  })

  it("reaches the layer as data, with the engine's preset attribute", {
    local_mocked_bindings(tip_preset_names = function() names(files), tip_preset_file = fake)
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(tip_pulse_dependency()$meta[["hovercraft-pulse-config"]])),
      simplifyVector = FALSE
    )
    expect_identical(config$presetLooks, list(modern = "ring", lively = "dot"))
    expect_identical(config$preset, tip_attribute("preset"))
  })

  it("has the real presets say none yet", {
    expect_length(tip_pulse_preset_looks(), 0L)
  })
})

describe("the nearest look when styles merge", {
  files <- list(modern = list(pulse = "ring"), lively = list(pulse = "dot"), sober = list())
  fake <- function(name) files[[name]]
  page_ops <- function(style) {
    deps <- tip_style_page(style)
    unlist(
      lapply(Filter(function(dep) !is.null(dep$meta[["hovercraft-ops"]]), deps), function(dep) {
        jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hovercraft-ops"]])), simplifyVector = FALSE)
      }),
      recursive = FALSE
    )
  }

  it("lets a nearer preset that carries a look beat a farther style's look, and keeps the style where the preset has none", {
    local_mocked_bindings(tip_preset_names = function() names(files), tip_preset_file = fake)
    expect_null(tip_style_over(tip_style("lively"), tip_style(pulse = "halo"))$pulse)
    expect_identical(tip_style_over(tip_style("sober"), tip_style(pulse = "halo"))$pulse, "halo")
    expect_identical(tip_style_over(tip_style("lively", pulse = "ring"), tip_style(pulse = "halo"))$pulse, "ring")
    expect_identical(tip_style_over(tip_style(class = "x"), tip_style(pulse = "halo"))$pulse, "halo")
  })

  it("lets the page's preset that carries a look beat a look the option gave the page", {
    local_mocked_bindings(tip_preset_names = function() names(files), tip_preset_file = fake)
    ops <- page_ops(tip_style("modern"))
    page <- Filter(function(op) identical(op$op, "page"), ops)[[1]]
    expect_identical(unlist(page$clear), tip_pulse_look_attribute())
    expect_null(Filter(function(op) identical(op$op, "page"), page_ops(tip_style("sober")))[[1]]$clear)
    expect_null(Filter(function(op) identical(op$op, "page"), page_ops(tip_style("modern", pulse = "halo")))[[1]]$clear)
  })

  it("reads only a field named pulse from a preset file", {
    local_mocked_bindings(
      tip_preset_names = function() "modern",
      tip_preset_file = function(name) list(pulse_x = "ring")
    )
    expect_length(tip_pulse_preset_looks(), 0L)
    local_mocked_bindings(tip_preset_file = function(name) list(pulse = list("ring")))
    expect_length(tip_pulse_preset_looks(), 0L)
  })

  it("sends an empty list of looks as an object", {
    config <- rawToChar(jsonlite::base64_dec(tip_pulse_dependency()$meta[["hovercraft-pulse-config"]]))
    expect_match(config, "\"presetLooks\":{}", fixed = TRUE)
  })
})

describe("the pulse's speed", {
  speed_of <- function(...) tip_style(motion = tip_motion(...))
  page_ops <- function(style) {
    unlist(
      lapply(Filter(function(dep) !is.null(dep$meta[["hovercraft-ops"]]), tip_style_page(style)), function(dep) {
        jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hovercraft-ops"]])), simplifyVector = FALSE)
      }),
      recursive = FALSE
    )
  }
  page_attributes <- function(style) Filter(function(op) identical(op$op, "page"), page_ops(style))[[1]]$attributes
  speed <- function() tip_pulse_speed_attribute()

  it("has a multiplier for each word of the engine's motion speed, and normal changes nothing", {
    expect_setequal(names(tip_pulse_speeds()), tip_motion_words("speed"))
    expect_identical(tip_pulse_speeds()[["normal"]], 1)
  })

  it("reads the engine's own multipliers, the ones its motion is timed by", {
    js <- paste(readLines(tip_path("www", "tip.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    found <- regmatches(js, regexpr("MOTION_SPEEDS = \\{[^}]*\\}", js))
    expect_length(found, 1L)
    pairs <- regmatches(found, gregexpr("[a-z]+: [0-9.]+", found))[[1]]
    engine <- stats::setNames(as.numeric(sub("^[a-z]+: ", "", pairs)), sub(": .*$", "", pairs))
    speeds <- tip_pulse_speeds()
    expect_identical(engine[order(names(engine))], speeds[order(names(speeds))])
    expect_true(grepl("MOTION_SPEC.speeds[cfg.speed]", js, fixed = TRUE))
  })

  it("is written on a tag from its style's tip_motion(speed =), and on nothing else", {
    for (word in tip_motion_words("speed")) {
      expect_match(
        as.character(tag_of(pulse = TRUE, style = speed_of(speed = word))),
        paste0(speed(), "=\"", word, "\""),
        fixed = TRUE
      )
    }
    expect_no_match(as.character(tag_of(pulse = TRUE)), speed(), fixed = TRUE)
    expect_no_match(as.character(tag_of(pulse = TRUE, style = speed_of(enter = "rise"))), speed(), fixed = TRUE)
    expect_no_match(as.character(tag_of(pulse = TRUE, style = "modern")), speed(), fixed = TRUE)
  })

  it("is the page's preset over the speed the option gave, as the look is", {
    local_mocked_bindings(
      tip_preset_names = function() c("dense", "sober"),
      tip_preset_file = function(name) if (name == "dense") list(motion = list(speed = "fast")) else list()
    )
    clear <- function(style) Filter(function(op) identical(op$op, "page"), page_ops(style))[[1]]$clear
    expect_identical(unlist(clear(tip_style("dense"))), speed())
    expect_null(clear(tip_style("sober")))
    expect_null(clear(tip_style("dense", motion = tip_motion(speed = "slow"))))
    expect_null(clear(speed_of(speed = "slow")))
  })

  it("is the same through a motion given alone to style =, and does not change the engine's motion", {
    alone <- tag_of(pulse = TRUE, style = tip_motion(speed = "slow"))
    expect_match(as.character(alone), paste0(speed(), "=\"slow\""), fixed = TRUE)
    expect_match(
      as.character(alone),
      paste0(tip_motion_attribute(), "=\"{&quot;speed&quot;:&quot;slow&quot;}\""),
      fixed = TRUE
    )
  })

  it("takes the nearer value when styles merge, one part at a time", {
    got <- tip_style_over(speed_of(speed = "fast"), speed_of(speed = "slow", enter = "rise"))
    expect_identical(got$moves$speed, "fast")
    expect_identical(got$motion, "rise")
    expect_identical(tip_style_over(speed_of(enter = "pop"), speed_of(speed = "slow"))$moves$speed, "slow")
  })

  it("reaches a page as the layer's page attribute, and a tag with no speed has none", {
    expect_identical(page_attributes(speed_of(speed = "fast"))[[speed()]], "fast")
    expect_null(page_attributes(tip_style(class = "x"))[[speed()]])
  })

  it("is replaced, not kept, when a tag gets a second tip, also inside a disabled control's wrapper", {
    first <- tip_on(htmltools::tags$button("Run"), "t", pulse = TRUE, style = speed_of(speed = "slow"))
    expect_no_match(as.character(tip_on(first, "t2", pulse = TRUE)), speed(), fixed = TRUE)
    off <- tip_on(
      htmltools::tags$button("Run"),
      "t",
      pulse = TRUE,
      when_disabled = "x",
      style = speed_of(speed = "slow")
    )
    again <- tip_on(off, "t2", pulse = TRUE, when_disabled = "y")
    expect_no_match(as.character(again), speed(), fixed = TRUE)
  })

  it("is kept on a table row's target", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2)),
      rows = tip_spec("{{ a }}", pulse = TRUE),
      style = speed_of(speed = "slow"),
      id = "t"
    )
    expect_match(paste(deparse(table$x), collapse = " "), paste0(speed(), "\\\":\\\"slow"), fixed = TRUE)
  })
})

describe("the speed a preset carries", {
  files <- list(
    modern = list(motion = list(enter = "fade", speed = "fast")),
    lively = list(motion = "pop"),
    sober = list()
  )
  fake <- function(name) files[[name]]

  it("is read from the preset's motion, and a preset with none, a word of enter only or an unknown word says nothing", {
    local_mocked_bindings(tip_preset_names = function() names(files), tip_preset_file = fake)
    expect_identical(tip_pulse_preset_speeds(), list(modern = "fast"))
    files$sober <- list(motion = list(speed = "sprint"))
    expect_identical(tip_pulse_preset_speeds(), list(modern = "fast"))
  })

  it("reaches the layer as data, with the multipliers and the attribute it reads", {
    local_mocked_bindings(tip_preset_names = function() names(files), tip_preset_file = fake)
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(tip_pulse_dependency()$meta[["hovercraft-pulse-config"]])),
      simplifyVector = FALSE
    )
    expect_identical(config$presetSpeeds, list(modern = "fast"))
    expect_equal(config$speeds, as.list(tip_pulse_speeds()))
    expect_identical(config$speed, tip_pulse_speed_attribute())
  })

  it("is the engine's own for dense and editorial, the presets that set a speed", {
    expect_identical(
      tip_pulse_preset_speeds(),
      list(dense = "fast", editorial = "slow", hud = "fast", terminal = "fast")
    )
  })

  it("sends an empty list as an object", {
    local_mocked_bindings(tip_preset_names = function() "sober", tip_preset_file = function(name) list())
    config <- rawToChar(jsonlite::base64_dec(tip_pulse_dependency()$meta[["hovercraft-pulse-config"]]))
    expect_match(config, "\"presetSpeeds\":{}", fixed = TRUE)
  })
})

describe("the pulse's colour", {
  it("is read from the pulse role before the accent, in all four rules of the stylesheet", {
    css <- paste(readLines(system.file("pulse", "pulse.css", package = "hovercraft")), collapse = " ")
    css <- gsub("[[:space:]]+", " ", css)
    inks <- regmatches(css, gregexpr("--hc-pulse-ink: var\\([^;]*;", css))[[1]]
    expect_length(inks, 4L)
    expect_true(all(grepl("^--hc-pulse-ink: var\\( ?--hovercraft-tip-pulse, var\\(--hovercraft-tip-accent, ", inks)))
  })
})
