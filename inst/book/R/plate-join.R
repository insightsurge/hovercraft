# Section "join": how a tip joins its item: the kind of join, its size and where along the item it lands
# (`tip_style(join = tip_join(type, size = , anchor = ))`). A plain word, `tip_style(join = "curve")`, is the join with
# its own size and the centre.

join_types <- c("an arrow" = "arrow", "a line" = "line", "a leader" = "leader", "a curve" = "curve", "none" = "none")
join_sizes <- c("its own size" = "", "small" = "small", "large" = "large")
join_anchors <- c(
  "the centre" = "center",
  "the start" = "start",
  "the end" = "end",
  "where the pointer entered" = "auto"
)

# A small or large size in the contract's range for the type: an arrow takes whole pixels, the lines 1 to 4.
join_size_number <- function(size, type) {
  if (!nzchar(size) || identical(type, "none")) {
    return("")
  }
  rule <- book_contract()$presets_fields$fields$join_size$by_join[[type]]
  as.character(if (identical(size, "small")) rule$min else rule$max)
}

join_code <- function(settings) {
  type <- choice(settings$type, join_types, "arrow")
  size <- join_size_number(choice(settings$size, join_sizes, ""), type)
  anchor <- choice(settings$anchor, join_anchors, "center")
  code_call(
    "tip_on",
    code_word("Median wait for the whole queue of waiting jobs", class = "target"),
    code_str(size_hint),
    style = code_call(
      "tip_style",
      join = code_call("tip_join", code_str(type), size = size, anchor = code_str(anchor))
    ),
    id = code_str("join_wait"),
    events = code_str("hint")
  )
}

join_steps <- function() {
  list(
    step(
      "Rest on *Median wait for the whole queue of waiting jobs*: the hint is joined to the word by an arrow.",
      "the hint has no join, or it is not an arrow.",
      tip_target("join_wait"),
      on_hint("join_wait")
    ),
    step(
      "Choose *a leader*, then rest on the word: an elbow runs from the tip to a dot on the word.",
      "the join stays an arrow, or the dot is missing.",
      "#join_type",
      on_hint("join_wait", when = chose("join_type", "leader", "arrow"))
    ),
    step(
      "Choose *large*: the stroke gets thicker. With an arrow chosen it is the square that grows, from 8 to 12 pixels.",
      "the join does not change size.",
      "#join_size",
      on_hint("join_wait", when = chose("join_size", "large", ""))
    ),
    step(
      "Choose *the end*: the join lands near the right end of the word, not in its middle.",
      "the join stays in the middle.",
      "#join_anchor",
      on_hint("join_wait", when = chose("join_anchor", "end", "center"))
    ),
    step(
      "Choose *none* for the join: nothing joins the tip to the word, and a size you chose is not written.",
      "a join is still drawn, or the code still gives a size.",
      "#join_type",
      on_hint("join_wait", when = chose("join_type", "none", "arrow"))
    )
  )
}

plate_join_ui <- function() {
  plate(
    "join",
    lede = htmltools::tagList(
      htmltools::tags$code("tip_join()"),
      "says how a tip joins its item: an arrow, a line, a leader (an elbow with a dot on the item), a curve, or",
      "nothing. Its size is the side of an arrow's square, a whole number from 8 to 12 pixels, or the stroke of the",
      "others, from 1 to 4 pixels with decimals; a size with a join of none is ignored, with a warning. Its anchor says",
      "where along the item's edge the join lands: the centre, the start or the end, or where the pointer entered the",
      "item. A key press or a tap has no point of entry and joins at the centre. A plain word as in",
      htmltools::tags$code("tip_style(join = \"curve\")"),
      "is the join with its own size and the centre."
    ),
    caption = paste(
      "One tag with a hint. Choosing nothing leaves the arrow of the default look; the colour of the join stays in the",
      "theme."
    ),
    steps = join_steps(),
    code = code_text(join_code(list())),
    log_empty = "Nothing yet. Rest on the word.",
    controls = htmltools::tagList(
      "Join the tip to its item with",
      choice_set("join_type", "Join", join_types),
      "at",
      choice_set("join_size", "Size", join_sizes),
      "landing on",
      choice_set("join_anchor", "Anchor", join_anchors)
    )
  )
}

plate_join_server <- function(input, output, session) {
  ticks <- steps_server(input, session, "join", join_steps())
  code <- shiny::reactive(
    join_code(list(type = input$join_type, size = input$join_size, anchor = input$join_anchor))
  )
  plate_code(input, output, session, "join", code)
  log_inputs(input, session, "join", c("join_wait_hint"))
  ticks
}
