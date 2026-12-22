# Section "shape": how the tip box itself is drawn (`tip_style(shape = tip_shape(...))`), on its own or on top of a
# preset, which keeps the rest of its look.

shape_names <- c(
  "a card" = "card",
  "a cut corner" = "cut",
  "a pill" = "pill",
  "an offset" = "offset",
  "an edge" = "edge"
)
shape_intensities <- c("its own" = "", "subtlest (-1)" = "-1", "usual (0)" = "0", "boldest (1)" = "1")
shape_colours <- c("from the preset or theme" = "", "blue" = "blue", "amber" = "amber")
shape_colour_code <- c(
  blue = 'c(light = "#1D4ED8", dark = "#93C5FD")',
  amber = 'c(light = "#B45309", dark = "#FBBF24")'
)
shape_presets <- c("no preset" = "", "modern" = "modern", "sober" = "sober", "swiss" = "swiss")

shape_code <- function(settings) {
  shape <- choice(settings$shape, shape_names, "card")
  intensity <- choice(settings$intensity, shape_intensities, "")
  if (identical(shape, "card")) {
    intensity <- ""
  }
  colour <- choice(settings$colour, shape_colours, "")
  preset <- choice(settings$preset, shape_presets, "")
  style_shape <- if (nzchar(intensity) || nzchar(colour)) {
    code_call(
      "tip_shape",
      code_str(shape),
      intensity = if (nzchar(intensity)) intensity else "",
      # One choice writes `color`, the other spelling of the same argument.
      colour = if (identical(colour, "blue")) shape_colour_code[[colour]] else "",
      color = if (identical(colour, "amber")) shape_colour_code[[colour]] else ""
    )
  } else {
    code_str(shape)
  }
  code_call(
    "tip_on",
    code_word("Median wait", class = "target"),
    code_str(size_hint),
    style = code_call("tip_style", if (nzchar(preset)) code_str(preset), shape = style_shape),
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
      "Choose *boldest (1)* for the strength: the cut, pill ends, offset shadow or edge bar grows to its boldest size.",
      "the shape stays at the same size.",
      "#shape_intensity",
      step_when(chose("shape_intensity", "1", ""))
    ),
    step(
      "Choose *an edge* with *blue*: the bar and small triangle take that colour in light and dark mode.",
      "there is no bar, or its colour does not change.",
      "#shape_colour",
      step_when(function(input) identical(input$shape_shape, "edge") && identical(input$shape_colour, "blue"))
    ),
    step(
      "Choose the preset *modern* with *an offset*: modern's colours stay, and the box has a thick edge and a hard shadow.",
      "the preset's colours go, or the shadow is soft.",
      "#shape_preset",
      step_when(function(input) identical(input$shape_preset, "modern") && identical(input$shape_shape, "offset"))
    )
  )
}

plate_shape_ui <- function() {
  plate(
    "shape",
    lede = htmltools::tagList(
      htmltools::tags$code("tip_style(shape =)"),
      "says how the tip box itself is drawn: a card (the default), a cut corner nearest the item, a pill with round",
      "ends, an offset with a thick edge and a hard shadow, or an edge with an accent bar and a small triangle that",
      "points at the item. Give",
      htmltools::tags$code("tip_shape(type, intensity = , colour = )"),
      "to tune the shape's strength from -1 (subtlest) through 0 (the engine's usual size) to 1 (boldest), or to give",
      "the shape its own colour for light and dark mode, and",
      htmltools::tags$code("color ="),
      "means the same. Each shape has its own size range; a card has no intensity.",
      "A plain word as in",
      htmltools::tags$code("tip_style(shape = \"cut\")"),
      "is the same as",
      htmltools::tagList(htmltools::tags$code("tip_shape(\"cut\")"), "."),
      "Given with a preset, it changes only the shape. A phone's sheet keeps the card."
    ),
    caption = paste(
      "One tag with a hint and a pin. Leave any part of tip_shape() out to keep what the preset or page gives, including",
      "the type."
    ),
    steps = shape_steps(),
    code = code_text(shape_code(list())),
    log_empty = "Nothing yet. Rest on the tag.",
    controls = htmltools::tagList(
      "Draw the tip as",
      choice_set("shape_shape", "Shape", shape_names),
      "at",
      choice_set("shape_intensity", "Strength", shape_intensities),
      "coloured",
      choice_set("shape_colour", "Shape colour", shape_colours),
      "with",
      choice_set("shape_preset", "Preset", shape_presets)
    )
  )
}

plate_shape_server <- function(input, output, session) {
  ticks <- steps_server(input, session, "shape", shape_steps())
  code <- shiny::reactive(
    shape_code(list(
      shape = input$shape_shape,
      intensity = input$shape_intensity,
      colour = input$shape_colour,
      preset = input$shape_preset
    ))
  )
  plate_code(input, output, session, "shape", code)
  log_inputs(input, session, "shape", c("shape_wait_hint", "shape_wait_pin", "shape_wait_pinned"))
  ticks
}
