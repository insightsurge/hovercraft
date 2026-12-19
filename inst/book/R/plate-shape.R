# Section "shape": how the tip box itself is drawn (`tip_style(shape = )`), on its own or on top of a preset, which
# keeps the rest of its look.

shape_names <- c("a card" = "card", "a cut corner" = "cut", "a pill" = "pill", "a block" = "block", "an edge" = "edge")
shape_presets <- c("no preset" = "", "modern" = "modern", "sober" = "sober")

shape_code <- function(settings) {
  shape <- choice(settings$shape, shape_names, "card")
  preset <- choice(settings$preset, shape_presets, "")
  code_call(
    "tip_on",
    code_word("Median wait", class = "target"),
    code_str(size_hint),
    style = code_call("tip_style", if (nzchar(preset)) code_str(preset), shape = code_str(shape)),
    pin = "TRUE",
    id = code_str("shape_wait"),
    events = code_chr(c("hint", "pin"))
  )
}

shape_steps <- function() {
  step_when <- function(when) on_hint("shape_wait", when = when)
  list(
    step(
      "Rest on *Median wait*: the hint is a card, a box with rounded corners and an arrow.",
      "the hint is not a rounded box.",
      tip_target("shape_wait"),
      on_hint("shape_wait")
    ),
    step(
      "Choose *a cut corner*, then rest on the tag: the corner nearest the word is cut at 45 degrees.",
      "every corner is still round, or a corner away from the word is cut.",
      "#shape_shape",
      step_when(chose("shape_shape", "cut", "card"))
    ),
    step(
      "Choose *a pill*: the hint has fully round ends, and the arrow stays above or below it.",
      "the ends stay square or only slightly round.",
      "#shape_shape",
      step_when(chose("shape_shape", "pill", "card"))
    ),
    step(
      paste(
        "Choose *an edge*: a thick bar in the accent colour runs down the start edge, and a small triangle on the side",
        "that faces the word takes the place of the arrow."
      ),
      "there is no bar, or the arrow is still drawn.",
      "#shape_shape",
      step_when(chose("shape_shape", "edge", "card"))
    ),
    step(
      "Choose the preset *modern* with *a block*: modern's colours stay, and the box has a thick edge and a hard shadow.",
      "the preset's colours go, or the shadow is soft.",
      "#shape_preset",
      step_when(function(input) identical(input$shape_preset, "modern") && identical(input$shape_shape, "block"))
    )
  )
}

plate_shape_ui <- function() {
  plate(
    "shape",
    lede = htmltools::tagList(
      htmltools::tags$code("tip_style(shape =)"),
      "says how the tip box itself is drawn: a card (the default), a cut corner nearest the item, a pill with round",
      "ends, a block with a thick edge and a hard shadow, or an edge with an accent bar and a small triangle that points",
      "at the item. Given with a preset, it changes only the shape. A phone's sheet keeps the card."
    ),
    caption = paste(
      "One tag with a hint and a pin. The colours of each shape come from the theme or the preset: the block's edge is",
      "the border, and the edge's bar the accent."
    ),
    steps = shape_steps(),
    code = code_text(shape_code(list())),
    log_empty = "Nothing yet. Rest on the tag.",
    controls = htmltools::tagList(
      "Draw the tip as",
      choice_set("shape_shape", "Shape", shape_names),
      "with",
      choice_set("shape_preset", "Preset", shape_presets)
    )
  )
}

plate_shape_server <- function(input, output, session) {
  ticks <- steps_server(input, session, "shape", shape_steps())
  code <- shiny::reactive(shape_code(list(shape = input$shape_shape, preset = input$shape_preset)))
  plate_code(input, output, session, "shape", code)
  log_inputs(input, session, "shape", c("shape_wait_hint", "shape_wait_pin", "shape_wait_pinned"))
  ticks
}
