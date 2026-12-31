# Section "presets": one tip's content in each of the presets, as a hint and as a pinned tip side by side, in light
# and in dark. The template and its record are those of section "parts" (plate-parts.R), so every block of a tip shows.
# Its number and title are in contents.R.

presets_more <- "The **business-hours** clock stops at night."

presets_code <- function(settings) {
  preset <- choice(settings$preset, hovercraft::tip_presets()$name, "modern")
  # Narrow tips under two words set far apart, so the pinned one and the hint sit side by side.
  tag <- function(word, id) {
    code_call(
      "tip_on",
      code_word(word),
      template = code_str("metric_card"),
      record = code_list(parts_record),
      more = code_str(presets_more),
      style = code_call("tip_style", code_str(preset), max_width = "260", pin_width = "260"),
      placement = code_str("bottom"),
      marker = code_str("underline"),
      pin = "TRUE",
      id = code_str(id),
      events = code_value(c("hint", "pin"))
    )
  }
  paste(
    c(
      "# The template, once: every block a tip can have",
      parts_template_code(),
      "",
      "# The same content twice, in one preset (tip_presets()$name lists them): pin one, rest on the other",
      code_call(
        "htmltools::div",
        tag("pin this", "presets_pin"),
        tag("rest on this", "presets_hint"),
        class = code_str("beside")
      )
    ),
    collapse = "\n"
  )
}

presets_steps <- function() {
  dark <- function(input) identical(input$page_mode, "dark")
  list(
    step(
      "Rest on *pin this*: a hint opens in the chosen preset, with a pin button in its corner.",
      "the hint has the page's own look, or no button.",
      tip_target("presets_pin"),
      on_hint("presets_pin")
    ),
    step(
      paste(
        "Press the pin button, then rest on *rest on this*: a pinned tip and a hint are on screen with the same words,",
        "look and button places."
      ),
      "the two differ in more than the pin button, Close and the Copy button a pinned tip adds.",
      tip_target("presets_pin"),
      on_pin("presets_pin")
    ),
    step(
      "Choose *editorial*, then pin *pin this* again: the fill, typeface and heading change; the words do not.",
      "a tip keeps the old look.",
      "#presets_preset",
      on_hint("presets_hint", when = chose("presets_preset", "editorial", "modern"))
    ),
    step(
      "Switch the page to dark, then rest on *rest on this*: the preset takes its dark colours.",
      "a tip stays light on a dark page.",
      "#presets .theme-set",
      on_hint("presets_hint", when = dark)
    )
  )
}

plate_presets_ui <- function() {
  presets <- hovercraft::tip_presets()
  plate(
    "presets",
    lede = inline_code(paste(
      "Each preset is a whole look: fill, typeface, heading, badge, code block and buttons, in light and in dark.",
      "`contrast` is the one for readers with low vision and for projectors, with its words at 7:1 or more.",
      "`tip_on(style =)` gives a tag one by name. Here the same content is drawn as a hint and as a pinned tip.",
      "Settings you add on top of a preset are not checked against it: try the mix before you ship it."
    )),
    caption = "One record and one template. Pin the left word, then rest on the right one.",
    steps = presets_steps(),
    code = code_text(presets_code(list())),
    log_empty = "Nothing yet. Rest on a word.",
    controls = htmltools::tagList(
      "Draw both tips in",
      choice_set("presets_preset", "Preset", stats::setNames(nm = presets$name), "modern"),
      "on a",
      theme_set("theme_presets", "Page colours", show_legend = FALSE),
      "page."
    )
  )
}

plate_presets_server <- function(input, output, session) {
  ticks <- steps_server(input, session, "presets", presets_steps())
  code <- shiny::reactive(presets_code(list(preset = input$presets_preset)))
  plate_code(input, output, session, "presets", code)
  log_inputs(input, session, "presets", c("presets_pin_hint", "presets_pin_pin", "presets_hint_hint"))
  ticks
}
