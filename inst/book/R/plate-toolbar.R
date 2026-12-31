# Section "toolbar": the buttons area of a tip (the pin button, Close and More): how far it sits in from the tip's edges,
# whether a chip sits behind it, and whether its buttons are round (`tip_style(toolbar = tip_toolbar(offset =, chip =,
# rounded =))`), on top of a preset. The icons of the buttons are shown in the section "words".

toolbar_presets <- c("sober" = "sober", "modern" = "modern")
toolbar_offsets <- c("the preset's" = "", "-12 px, over the edge" = "-12", "3 px" = "3", "8 px" = "8")
toolbar_chips <- c("the preset's" = "", "on" = "TRUE", "off" = "FALSE")
toolbar_corners <- c("the preset's" = "", "round" = "TRUE", "square" = "FALSE")

toolbar_code <- function(settings) {
  preset <- choice(settings$preset, toolbar_presets, "sober")
  offset <- choice(settings$offset, toolbar_offsets, "")
  chip <- choice(settings$chip, toolbar_chips, "")
  rounded <- choice(settings$rounded, toolbar_corners, "")
  edits <- c(offset, chip, rounded)
  code_call(
    "tip_on",
    code_word("Median wait", class = "target"),
    code_str(size_hint),
    style = code_call(
      "tip_style",
      code_str(preset),
      toolbar = if (any(nzchar(edits))) code_call("tip_toolbar", offset = offset, chip = chip, rounded = rounded)
    ),
    pin = "TRUE",
    id = code_str("toolbar_wait"),
    events = code_chr(c("hint", "pin"))
  )
}

toolbar_steps <- function() {
  step_when <- function(when) on_hint("toolbar_wait", when = when)
  list(
    step(
      paste(
        "Rest on *Median wait*: the hint has a pin button in its corner, drawn as the preset draws it. Sober sets no",
        "chip and square buttons; modern sets a chip, round buttons and an offset of -12 px."
      ),
      "the hint has no button in its corner, or it is not the preset's.",
      tip_target("toolbar_wait"),
      on_hint("toolbar_wait")
    ),
    step(
      "Choose an offset of *-12 px*, then rest on the tag: the pin button moves out until it sits over the tip's edge.",
      "the button stays where it was, or the hint is cut off at the corner.",
      "#toolbar_offset",
      step_when(chose("toolbar_offset", "-12", ""))
    ),
    step(
      "Choose *on* for the chip: a small fill, edge and shadow appear behind the button, in the tip's own colours.",
      "the button has no fill behind it, or the fill is not the tip's.",
      "#toolbar_chip",
      step_when(chose("toolbar_chip", "TRUE", ""))
    ),
    step(
      "Choose *round* corners: the buttons turn from squares into circles, and the offset and the chip stay.",
      "the corners do not change, or the offset or the chip is lost.",
      "#toolbar_rounded",
      step_when(chose("toolbar_rounded", "TRUE", ""))
    ),
    step(
      paste(
        "Choose the preset *modern*, then turn the chip *off*: modern's chip goes, and its round buttons and its offset",
        "stay."
      ),
      "the chip stays, or the other values of modern go with it.",
      "#toolbar_chip",
      step_when(function(input) identical(input$toolbar_preset, "modern") && identical(input$toolbar_chip, "FALSE"))
    )
  )
}

plate_toolbar_ui <- function() {
  plate(
    "toolbar",
    lede = htmltools::tagList(
      htmltools::tags$code("tip_toolbar()"),
      "sets how the buttons area of a tip looks: how far it sits in from the tip's top and end edges, from -16 to 8",
      "pixels (below 0 the buttons sit over the edge), whether a chip sits behind it, and whether its buttons are round.",
      "A preset sets some of these; a value you give changes only that one, and the nearest value wins, but a preset",
      "set nearer the tip than your value wins over it. The offset takes whole pixels only, and a corner set in the",
      htmltools::tags$code("buttons"),
      "block of a theme beats round corners. Give it to",
      htmltools::tags$code("tip_style(toolbar =)"),
      "or as",
      htmltools::tags$code("style ="),
      "."
    ),
    caption = paste(
      "One tag with a hint and a pin. Choosing nothing leaves the preset's own look; the colours of the buttons stay in",
      "the theme, and their icons are in the section on the tip's words."
    ),
    steps = toolbar_steps(),
    code = code_text(toolbar_code(list())),
    log_empty = "Nothing yet. Rest on the tag.",
    controls = htmltools::tagList(
      "Start from",
      choice_set("toolbar_preset", "Preset", toolbar_presets),
      "and put the buttons",
      choice_set("toolbar_offset", "Offset", toolbar_offsets),
      "from the edge, with a chip",
      choice_set("toolbar_chip", "Chip", toolbar_chips),
      "and",
      choice_set("toolbar_rounded", "Corners", toolbar_corners),
      "corners"
    )
  )
}

plate_toolbar_server <- function(input, output, session) {
  ticks <- steps_server(input, session, "toolbar", toolbar_steps())
  code <- shiny::reactive(
    toolbar_code(
      list(
        preset = input$toolbar_preset,
        offset = input$toolbar_offset,
        chip = input$toolbar_chip,
        rounded = input$toolbar_rounded
      )
    )
  )
  plate_code(input, output, session, "toolbar", code)
  log_inputs(input, session, "toolbar", c("toolbar_wait_hint", "toolbar_wait_pin", "toolbar_wait_pinned"))
  ticks
}
