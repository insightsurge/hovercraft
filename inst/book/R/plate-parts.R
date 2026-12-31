# Section "parts": the three helpers that style each part of a tip (`tip_base()`, `tip_font()`, `tip_box()`), given to
# `tip_theme()` by block, and `+` to add two themes. Its number and title are in contents.R.

parts_looks <- c("a teal band" = "band", "a serif note" = "serif")

parts_how <- c("in one tip_theme() call" = "one", "as two themes added with +" = "plus")

# A colour with its dark one: c(light = "#0f766e", dark = "#5eead4"). Every colour here is a pair, so each reads in
# both modes.
parts_pair <- function(light, dark) code_call("c", light = code_str(light), dark = code_str(dark))

# The tip a theme dresses: a template with a heading (title and badge), a body (text, fields and code) and a foot. The
# template is the same for every look, so only the theme changes what is drawn.
parts_template_code <- function() {
  code_call(
    "tip_define",
    metric_card = code_call(
      "tip_template",
      head = code_call(
        "list",
        code_call(
          "tip_title",
          code_str("{{ name }}"),
          kicker = code_str("{{ desk }}"),
          meta = code_str("{{ period }}"),
          icon = code_call(
            "htmltools::HTML",
            code_str(
              paste0(
                "<svg viewBox='0 0 24 24' fill='none' stroke='currentColor' stroke-width='2' ",
                "stroke-linecap='round' stroke-linejoin='round'>",
                "<path d='M3 17l6-6 4 4 8-8'/><path d='M14 7h7v7'/></svg>"
              )
            )
          )
        ),
        code_call("tip_badge", code_str("{{ status }}"), status = code_str("{{ tone }}"))
      ),
      body = code_call(
        "list",
        code_call("tip_text", code_str("{{ note }}")),
        code_call("tip_fields", Owner = code_str("{{ owner }}"), Region = code_str("{{ region }}")),
        code_call("tip_code", code_str("query"), language = code_str("r"), copy = "TRUE")
      ),
      foot = code_call("tip_text", code_str("{{ updated }}"))
    )
  )
}

parts_record <- list(
  name = "Median wait",
  desk = "Support desk",
  period = "Last seven days",
  status = "Rising",
  tone = "warning",
  note = "Time from a ticket opening to its first reply, in business hours.",
  owner = "R. Okafor",
  region = "Coast",
  query = "median(tickets$wait_hours)",
  updated = "Updated Monday, 07:30"
)

# What each look sets: the base, and the blocks in the order tip_theme() lists them. `late` names the blocks that go
# in the second theme when the look is added with `+`: they set no colour, so that theme alone has nothing to measure.
# The band spells the word colour as `colour`, the note as `color`; both mean the same.
parts_look <- function(look) {
  if (identical(look, "serif")) {
    return(list(
      base = code_call(
        "tip_base",
        fill = parts_pair("#fdf6e3", "#2b2418"),
        color = parts_pair("#3b3224", "#f1e6cc"),
        border = parts_pair("#d9c9a3", "#5a4c33"),
        family = code_str("Georgia, serif"),
        size = code_str("15px"),
        radius = "12",
        shadow = code_str("none"),
        inset_shadow = code_str("inset 0 0 0 3px rgba(180, 140, 60, 0.35)"),
        padding = "14",
        padding_x = "22",
        link = parts_pair("#8a3b12", "#f0b58a"),
        focus = parts_pair("#8a3b12", "#f0b58a")
      ),
      blocks = list(
        text = code_call("tip_font", lineheight = "1.5"),
        badge = code_call(
          "tip_box",
          fill = parts_pair("#f1e6c8", "#3d3322"),
          color = parts_pair("#3b3224", "#f1e6cc"),
          border = parts_pair("#d9c9a3", "#5a4c33"),
          radius = "20",
          padding = "6"
        ),
        value = code_call("tip_font", weight = "600", color = parts_pair("#3b3224", "#f1e6cc")),
        output = code_call(
          "tip_box",
          fill = parts_pair("#f1e6c8", "#1f1a11"),
          border = parts_pair("#d9c9a3", "#5a4c33"),
          radius = "6",
          padding = "8",
          font = code_call("tip_font", family = code_str("Menlo, monospace"), size = code_str("0.9em"))
        ),
        more = code_call("tip_box", color = parts_pair("#8a3b12", "#f0b58a"), radius = "6")
      ),
      late = "text"
    ))
  }
  list(
    base = code_call(
      "tip_base",
      fill = parts_pair("#ffffff", "#1e293b"),
      colour = parts_pair("#0f172a", "#f1f5f9"),
      border = parts_pair("#cbd5e1", "#475569"),
      border_width = "2",
      radius = "10",
      shadow = code_str("0 6px 18px rgba(15, 23, 42, 0.18)"),
      muted = parts_pair("#475569", "#cbd5e1"),
      accent = parts_pair("#0f766e", "#5eead4")
    ),
    blocks = list(
      heading = code_call(
        "tip_box",
        fill = parts_pair("#0f766e", "#134e4a"),
        colour = parts_pair("#ffffff", "#f0fdfa"),
        padding = "10",
        bleed = "TRUE"
      ),
      kicker = code_call(
        "tip_font",
        case = code_str("upper"),
        size = code_str("0.8em"),
        colour = parts_pair("#ccfbf1", "#99f6e4")
      ),
      meta = code_call("tip_font", colour = parts_pair("#ccfbf1", "#99f6e4")),
      title = code_call(
        "tip_font",
        weight = "700",
        case = code_str("upper"),
        tracking = "0.05",
        size = code_str("0.9em"),
        colour = parts_pair("#ffffff", "#f0fdfa")
      ),
      label = code_call("tip_font", case = code_str("upper"), size = code_str("0.8em"), tracking = "0.04"),
      code = code_call(
        "tip_box",
        fill = parts_pair("#f1f5f9", "#0f172a"),
        colour = parts_pair("#0f172a", "#e2e8f0"),
        radius = "4",
        font = code_call("tip_font", family = code_str("Menlo, monospace"), size = code_str("0.85em"))
      ),
      foot = code_call("tip_font", style = code_str("italic")),
      # The buttons sit on the band: a chip in the tip's own fill keeps them readable there.
      buttons = code_call(
        "tip_box",
        fill = parts_pair("#ffffff", "#1e293b"),
        border = parts_pair("#0f766e", "#5eead4"),
        radius = "6"
      )
    ),
    late = c("label", "foot")
  )
}

# The theme as code, in one call or in two joined with `+`.
parts_theme_code <- function(look, how) {
  made <- parts_look(look)
  early <- c(list(base = made$base), made$blocks[setdiff(names(made$blocks), made$late)])
  late <- made$blocks[intersect(names(made$blocks), made$late)]
  if (identical(how, "plus")) {
    return(paste0(
      "# The colours in one theme, the rest added with +\n",
      "theme <- ",
      do.call(code_call, c(list("tip_theme"), early)),
      " +\n  ",
      code_indent(do.call(code_call, c(list("tip_theme"), late)))
    ))
  }
  paste0(
    "# The whole tip in base, each block in its own helper\n",
    "theme <- ",
    do.call(code_call, c(list("tip_theme"), early, late))
  )
}

parts_code <- function(settings) {
  look <- choice(settings$look, parts_looks, "band")
  how <- choice(settings$how, parts_how, "one")
  tag <- code_call(
    "tip_on",
    code_word("median wait"),
    template = code_str("metric_card"),
    record = code_list(parts_record),
    more = code_str("The **business-hours** clock stops at night."),
    style = "theme",
    marker = code_str("underline"),
    pin = "TRUE",
    id = code_str("parts_tip"),
    events = code_value(c("hint", "pin"))
  )
  paste(
    c(
      "# The template, once: a heading, a body and a foot",
      parts_template_code(),
      "",
      parts_theme_code(look, how),
      "",
      "# The theme goes to the tag as its style",
      code_sentence("This week the", tag, "is the number to watch.")
    ),
    collapse = "\n"
  )
}

parts_steps <- function() {
  dark <- function(input) identical(input$page_mode, "dark")
  list(
    step(
      paste(
        "Rest on *median wait* with the *teal band*: the heading is a band that reaches the tip's edges, its title is",
        "in capitals, and the labels Owner and Region are in smaller capitals, in the quiet colour. The tip's edge is",
        "2 pixels wide."
      ),
      "the heading stops short of the edges, or the title keeps the body's letters.",
      tip_target("parts_tip"),
      on_hint("parts_tip", when = chose("parts_look", "band", "band"))
    ),
    step(
      paste(
        "Choose *a serif note*, then rest on the tag: the tip is cream in Georgia at 15 pixels, with roomier lines,",
        "a round badge, more room at its two sides than above and below, and a soft gold line inside its edge."
      ),
      "the tip keeps the teal band's look.",
      "#parts_look",
      on_hint("parts_tip", when = chose("parts_look", "serif", "band"))
    ),
    step(
      "Switch the page to dark, then rest on the tag: each colour in the theme takes its dark one.",
      "a colour stays light, or words fade into their fill.",
      "#parts .theme-set",
      on_hint("parts_tip", when = dark)
    ),
    step(
      paste(
        "Choose *two themes added with +*, then rest on the tag: the tip is the same as in one call, and the note",
        "under the figure has no warning."
      ),
      "the sum differs from the one call, or the right side's blocks are lost.",
      "#parts_how",
      on_hint("parts_tip", when = chose("parts_how", "plus", "one"))
    ),
    step(
      paste(
        "With the *teal band*, pin the tip: More takes the theme's teal, and the close button on the band is a white",
        "chip with a teal edge."
      ),
      "More keeps the tip's words, or the close button is lost on the band.",
      tip_target("parts_tip"),
      on_pin("parts_tip", when = chose("parts_look", "band", "band"))
    )
  )
}

plate_parts_ui <- function() {
  plate(
    "parts",
    lede = inline_code(paste(
      "`tip_theme()` styles each part of a tip, not only its colours. `base = tip_base()` is the whole tip: its fill,",
      "words, edge and the edge's width (`border_width`), corner, shadow and a shadow inside the edge (`inset_shadow`), typeface and size, the space inside it",
      "(`padding` for all four sides, and `padding_x` where the two sides differ), and the colours its parts share (`muted` for a field's label",
      "and the foot, `link`, `accent` for More and the buttons, and `focus`). A block of words takes a `tip_font()`:",
      "`kicker`, `title`, `meta`, `text`, `label`, `value` and `foot`; `tip_title(kicker =, meta =, icon =)` writes the lines",
      "above and below the title and an icon before it (`FALSE` turns off a preset's icon). A block with a box takes a `tip_box()`: `heading`, `badge`,",
      "`code`, `output`, `more` and `buttons`. A colour may be a pair with a dark one, a bare number or text of whole digits is pixels, and",
      "other text carries its unit. Two themes add up with `+`, and the right side wins value by value. With a preset,",
      "the preset's own `muted`, `link`, `accent` and `focus` that the theme leaves out are measured for contrast on the",
      "fill the theme gives, so give your own in `tip_base()` when one warns. With no `muted` and no code background,",
      "the quiet words and the code's fill that the hovercraft tip engine mixes from the words are measured too, and so",
      "is a preset's title icon on the heading; an edge is yours to choose and is never measured."
    )),
    caption = paste(
      "One tag and one template, dressed in two looks. Each colour is a light and dark pair, and each is measured for",
      "contrast when the theme is made."
    ),
    steps = parts_steps(),
    code = code_text(parts_code(list())),
    log_empty = "Nothing yet. Rest on the tag.",
    controls = htmltools::tagList(
      "Dress the tip in",
      choice_set("parts_look", "Look", parts_looks),
      "and build the theme",
      choice_set("parts_how", "Build", parts_how),
      "on a",
      theme_set("theme_parts", "Page colours", show_legend = FALSE),
      "page."
    )
  )
}

plate_parts_server <- function(input, output, session) {
  ticks <- steps_server(input, session, "parts", parts_steps())
  code <- shiny::reactive(parts_code(list(look = input$parts_look, how = input$parts_how)))
  plate_code(input, output, session, "parts", code)
  log_inputs(input, session, "parts", c("parts_tip_hint", "parts_tip_pin"))
  ticks
}
