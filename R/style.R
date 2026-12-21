# Styles. A style is how the tip box looks: a preset (a named look the engine ships), a theme (colours, corner, font)
# and a class on the box. `style =` takes a preset name, a tip_style() or one part of a style, and one helper turns
# every accepted form into the one object. R writes what the engine already reads: its preset and class attributes,
# and CSS variables for a theme. Nothing here edits the engine.

tip_style_abort <- function(message, ..., class = NULL, call, .envir = parent.frame()) {
  tip_abort(message, class = c(class, "hc_error_style"), ..., call = call, .envir = .envir)
}

# The preset names the engine ships, from its page contract, and the word that turns an inherited preset off.
tip_preset_names <- function() unlist(tip_contract()$presets)

tip_preset_none <- function() tip_contract()$presets_none

# A preset's own file, as the engine ships it: its label, its sentence and its roles for light and dark.
tip_preset_file <- function(name) jsonlite::read_json(tip_path("presets", paste0(name, ".json")))

# A preset: NULL, or one name from tip_presets() or "none". A string that holds `:` or `;` is CSS, which `style` never
# takes (a user comes from `tags$span(style = )` or reactable's `colDef(style = )`), and says so.
tip_style_preset <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg_string(x, arg, call = call)
  if (grepl("[:;]", x)) {
    tip_style_abort(
      c(
        "{.arg {arg}} is not inline CSS: {.val {x}}.",
        i = paste0(
          "It takes nothing ({.code NULL}), a preset name from {.fn tip_presets}, a {.fn tip_style}, ",
          "or one part of a style such as a {.fn tip_theme}."
        ),
        i = paste0(
          "Use {.fn tip_theme} for colours, the corner and the font, ",
          "and {.code tip_style(class = )} for your own CSS."
        )
      ),
      class = "hc_error_style_css",
      call = call
    )
  }
  known <- c(tip_preset_names(), tip_preset_none())
  if (!x %in% known) {
    tip_style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which is not a preset.",
        i = paste0("The presets are ", paste0("{.val ", known, "}", collapse = ", "), ".", tip_near(x, known))
      ),
      call = call
    )
  }
  x
}

# A class for the tip box: NULL (inherit), "" (clear an inherited class) or class names, as a vector or as text with
# spaces. Each name is checked against the engine's pattern and its reserved prefix, so a bad name stops here and not
# as a console line in the browser.
tip_style_class <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg(
    checkmate::check_character(x, any.missing = FALSE, min.len = 1L),
    arg,
    paste0(
      "Give class names as a character vector or as text with spaces, {.code \"\"} to clear an inherited class, ",
      "or {.code NULL}."
    ),
    call
  )
  tokens <- unique(unlist(strsplit(trimws(x), "[[:space:]]+")))
  tokens <- tokens[nzchar(tokens)]
  bad <- tokens[!grepl(tip_rules()$class$pattern, tokens, perl = TRUE)]
  if (length(bad)) {
    tip_style_abort(
      c(
        "{.arg {arg}} has {.val {bad}}, which {?is/are} not a class name.",
        i = "A class name has letters, digits, {.val -} and {.val _}, and does not start with a digit."
      ),
      call = call
    )
  }
  reserved <- tip_names()$css
  clash <- tokens[startsWith(tokens, reserved)]
  if (length(clash)) {
    tip_style_abort(
      c(
        "{.arg {arg}} has {.val {clash}}, which starts with {.val {reserved}}.",
        i = "The tip's own classes use that start; choose another name."
      ),
      call = call
    )
  }
  paste(tokens, collapse = " ")
}

# The size and motion settings of a tip: the engine's preset fields that a page or a tag may also set. Their names are
# the arguments of tip_style(); the range or the choices come from the engine's page contract, tip.json.
tip_size_fields <- c("motion", "gap", "max_width", "pin_width")

tip_size_field <- function(name) tip_contract()$presets_fields$fields[[name]]

# A whole number in the engine's range for `arg` (px), whose preset field is `field`: NULL, or the number as an
# integer. A number outside the range, or with a fraction, is a classed error that names the range.
tip_style_number <- function(x, arg, call, field = arg) {
  tip_check_value(tip_size_field(field), x, arg, call)
}

# `motion =`, a word or a tip_motion(), as a tip_motion(): a word is how a tip enters.
tip_style_motion <- function(x, arg, call) {
  if (is.null(x) || inherits(x, "hc_motion")) {
    return(x)
  }
  new_tip_motion(list(enter = tip_motion_word(x, "enter", arg, call)))
}

# `toolbar =`: NULL, or a tip_toolbar().
tip_style_toolbar_arg <- function(x, arg, call) {
  if (is.null(x) || inherits(x, "hc_toolbar")) {
    return(x)
  }
  tip_style_abort(
    c(
      "{.arg {arg}} must be made with {.fn tip_toolbar}, not {.obj_type_friendly {x}}.",
      i = "Give {.code tip_toolbar(offset = , chip = , rounded = , icons = )}, or {.code NULL} to inherit."
    ),
    class = "hc_error_style_toolbar",
    call = call
  )
}

# `pulse =`: NULL, or one of the looks of the pulse. A style says how the pulse is drawn and turns nothing on.
tip_style_pulse <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!isTRUE(checkmate::check_choice(x, tip_pulse_looks()))) {
    tip_style_abort(
      c(
        "{.arg {arg}} must be one of the looks of the pulse, {.val {tip_pulse_looks()}}.",
        i = "{.code tip_style(pulse = )} sets only the look; {.code tip_on(pulse = TRUE)} turns the pulse on."
      ),
      class = "hc_error_style_pulse",
      call = call
    )
  }
  x
}

# `join =`: NULL, or one of the joins the engine draws.
tip_style_join <- function(x, arg, call) {
  tip_check_value(tip_size_field("join"), x, arg, call, what = "a join", class = "hc_error_style_join")
}

# `join =`: a word, or a tip_join(), as a tip_join() (a word is a join with no size and no anchor).
tip_style_join_part <- function(x, arg, call) {
  if (inherits(x, "hc_join") || is.null(x)) {
    return(x)
  }
  new_tip_join(tip_style_join(x, arg, call))
}

new_tip_style <- function(
  preset = NULL,
  theme = NULL,
  class = NULL,
  motion = NULL,
  gap = NULL,
  max_width = NULL,
  pin_width = NULL,
  toolbar = NULL,
  join = NULL,
  pulse = NULL,
  join_size = NULL,
  join_anchor = NULL,
  shape = NULL,
  shape_intensity = NULL,
  shape_colour = NULL,
  join_colour = NULL
) {
  # A style keeps how a tip enters in `motion`, as a word, and the other parts of a tip_motion() in `moves`.
  moves <- NULL
  if (inherits(motion, "hc_motion")) {
    rest <- unclass(motion)[names(motion) != "enter"]
    moves <- if (length(rest)) rest
    motion <- motion$enter
  }
  # The icons of a tip_toolbar() are kept in `icons`, and its other parts in `buttons`.
  icons <- toolbar$icons
  buttons <- unclass(toolbar)[setdiff(names(toolbar), "icons")]
  structure(
    list(
      preset = preset,
      theme = theme,
      class = class,
      shape = shape,
      shape_intensity = shape_intensity,
      shape_colour = shape_colour,
      motion = motion,
      gap = gap,
      max_width = max_width,
      pin_width = pin_width,
      buttons = if (length(buttons)) buttons,
      icons = icons,
      join = join,
      join_size = join_size,
      join_anchor = join_anchor,
      join_colour = join_colour,
      pulse = pulse,
      moves = moves
    ),
    class = "hc_style"
  )
}

# `near` over `far` for a colour of light and dark (a shape's or a join's). A single colour sets both modes and replaces
# a far pair; a dark-only pair keeps the far light colour.
tip_mode_colour_over <- function(near_colour, far_colour) {
  if (is.null(near_colour) || is.null(far_colour)) {
    return(near_colour %||% far_colour)
  }
  if (identical(names(near_colour), "dark") && "light" %in% names(far_colour)) {
    return(c(light = unname(far_colour[["light"]]), near_colour))
  }
  near_colour
}

# A dark-only `colour` that replaces a farther raw token for its role: the token had been the light colour, so its value
# becomes the light colour of the pair. A token that is no colour (a length, CSS text) cannot be one, so the dark colour
# stands alone and a warning says the token's value is left out.
tip_colour_over_token <- function(colour, token, var) {
  if (!identical(names(colour), "dark")) {
    return(colour)
  }
  light <- tip_read_colour(token)[["light"]]
  if (is.null(light)) {
    tip_warn(
      c(
        "{.code {var}} is {.val {token}}, not a colour, so it cannot be the light colour next to a dark-only colour.",
        i = "The dark colour is used and the variable's value is left out. Give both {.field light} and {.field dark}."
      ),
      class = "hc_warning_style_colour",
      .frequency = "once",
      .frequency_id = paste0("hc-colour-token-", var)
    )
    return(colour)
  }
  c(light = light, colour)
}

# `near` over `far`, part by part: a spec's style and the table's, where a part set nearer wins and the rest comes from
# the table. Either may be NULL.
tip_style_over <- function(near, far) {
  if (is.null(near) || is.null(far)) {
    return(near %||% far)
  }
  # A theme on each side merges value by value, the nearer winning; each was checked for contrast when it was made.
  theme <- near$theme %||% far$theme
  if (!is.null(near$theme) && !is.null(far$theme)) {
    theme <- withCallingHandlers(far$theme + near$theme, hc_warning_contrast = function(w) {
      invokeRestart("muffleWarning")
    })
  }
  # A nearer preset that carries a look of the pulse beats a farther style's look, and a style on the same element beats
  # the preset.
  pulse <- near$pulse
  if (is.null(pulse) && !is.null(far$pulse) && !is.null(tip_pulse_preset_looks()[[near$preset %||% ""]])) {
    far$pulse <- NULL
  }
  # The colours a style keeps beside its theme (tip_shape(colour = ), tip_join(colour = )): a colour set nearer drops
  # a farther raw token for its role (its value stands as the light colour of a dark-only colour), and a token set
  # nearer drops a farther colour.
  colours <- list()
  for (field in tip_style_colours) {
    var <- tip_part_var(NULL, field)
    near_token <- var %in% names(near$theme$tokens)
    if (!near_token || !is.null(near[[field]])) {
      colours[[field]] <- tip_mode_colour_over(near[[field]], far[[field]])
    }
    if (!is.null(near[[field]]) && !near_token && var %in% names(theme$tokens)) {
      # A far style that has a colour of its own for the role already dropped its token (tip_style_theme_for_css()).
      if (is.null(far[[field]])) {
        colours[[field]] <- tip_colour_over_token(colours[[field]], theme$tokens[[var]], var)
      }
      theme$tokens[[var]] <- NULL
      if (!length(theme$tokens)) {
        theme$tokens <- list()
      }
    }
  }
  new_tip_style(
    near$preset %||% far$preset,
    theme,
    near$class %||% far$class,
    tip_motion_over(tip_style_moving(near), tip_style_moving(far)),
    near$gap %||% far$gap,
    near$max_width %||% far$max_width,
    near$pin_width %||% far$pin_width,
    tip_toolbar_over(tip_style_toolbar(near), tip_style_toolbar(far)),
    near$join %||% far$join,
    pulse %||% far$pulse,
    tip_join_size_over(near$join_size, far$join_size, near$join %||% far$join),
    near$join_anchor %||% far$join_anchor,
    near$shape %||% far$shape,
    tip_shape_intensity_over(near, far),
    colours$shape_colour,
    colours$join_colour
  )
}

# The toolbar of a style as one tip_toolbar(), or NULL.
tip_style_toolbar <- function(style) {
  parts <- new_tip_toolbar(c(style$buttons, list(icons = style$icons)))
  if (length(parts)) parts
}

# The motion of a style as one tip_motion(), or NULL.
tip_style_moving <- function(style) {
  parts <- new_tip_motion(c(list(enter = style$motion), style$moves))
  if (length(parts)) parts
}

#' How the tips look
#'
#' `r lifecycle::badge("experimental")`
#' Bundles what makes a tip look the way it does: a preset (a named look), a theme (colours, corner, font and each part
#' of a tip), the shape of the tip box, how it joins its item, the look of its buttons area, a class on the tip box,
#' and how it enters and how big it is. Give the
#' result as `style =` to [tip_on()] for one tag, to [tip_table()] or [tip_spec()], or to [use_hovercraft()] for the
#' whole page.
#' A preset is a look to edit: give it with the theme and toolbar you want changed, as in
#' `tip_style("modern", theme = tip_theme(heading = tip_box(fill = "#b91c1c")))`, and it keeps the rest.
#' A preset was drawn as a whole. What you add on top of it, such as a shape, a join or a colour, is not checked against
#' it, and can give a result its author did not plan, better or worse. Try the mix before you ship it.
#' A part left out is left alone: it is inherited from the page, or from the page's own bslib variables. A style for
#' every page of an app can also be set once, with `options(hovercraft.style = )`; see [use_hovercraft()].
#'
#' A value set nearer the tip wins: a tag's `style` beats the page's. A theme is merged value by value, so a tag that
#' sets only `bg` keeps the page's `text`, and a block it leaves out keeps the page's. A preset is replaced as a whole
#' by the nearer one, and `"none"` clears an inherited preset. A theme beats a preset set at the same place or further
#' out, value by value, so `tip_style("sober", theme = ...)` is sober with those values changed; a preset set nearer
#' the tip than a theme beats that theme.
#'
#' A theme given with a preset is checked for contrast against that preset: a role the theme leaves out, such as the
#' fill or the code background, is taken from the preset, and so are its `muted`, `link`, `accent` and `focus` colours,
#' which are measured on the fill the theme gives. The warning names the ones to give in
#' `tip_theme(base = tip_base())`. A theme made beforehand and kept in a variable was already checked against the
#' default tip of bslib when it was made. A preset set for the whole page in [use_hovercraft()] is not known to a tag's theme, which is checked against the
#' default of bslib.
#'
#' @section The class:
#' `class` puts class names on the tip box, so your own CSS can restyle it. Give class names as a vector
#' (`c("wide", "audit-tip")`) or as text with spaces (`"wide audit-tip"`), `""` to clear a class the page or a parent
#' set, or `NULL` to inherit. A name has letters, digits, `-` and `_` and does not start with a digit, and must not
#' start with `hc-tip`, which the tip's own classes use; R stops on a bad name, where the browser would only drop it
#' with a line in its console. The nearest class wins as a whole and the classes are not added together: a tag's
#' `class = "wide"` replaces a page's `class = "brand"`.
#'
#' @section Size and motion:
#' `motion` is how a tip moves: a word for how it enters (`"fade"`, `"slide"`, `"rise"`, `"scale"`, `"pop"` or
#' `"none"`), or a [tip_motion()] with its exit, speed, what happens between two items and the delay. `join`
#' is how a tip joins its item: `"arrow"` (the default, unless the preset says otherwise), `"line"`,
#' `"leader"` (an elbow with a dot on the item), `"curve"` or `"none"`; a [tip_join()] adds its size, where along
#' the item it lands, and its colour. A table row's tip opens at the pointer and draws no join; the tips of cells and
#' headers draw one.
#' `gap` is the space between the tag and the tip, `max_width` the widest a hint grows, and `pin_width` the widest a
#' pinned tip grows, all in pixels and all whole numbers. R checks them against the ranges in the hovercraft tip
#' engine's page contract, so a value outside one stops with an error that names it. A tip is also kept inside the
#' window.
#'
#' They are written the way a theme is, on the page or on one tag, and a value set nearer the tip wins, one value at a
#' time: a tag that sets only `gap` keeps the page's `motion`, and `motion` merges part by part. They apply with a
#' preset or without one.
#' A reader's reduced-motion setting always wins over every entrance but `"none"`, leaving only a very short fade; the
#' hovercraft tip engine does this, and nothing here switches it off.
#'
#' A preset has a delay of its own, which `tip_motion(delay = )` changes.
#'
#' @section The shape:
#' `r lifecycle::badge("experimental")`
#' `shape` says how the tip box itself is drawn: `"card"` (the default, a rounded box), `"cut"` (the corner nearest the
#' item cut at 45 degrees; a larger rounded corner in a browser that cannot cut one), `"pill"` (fully rounded ends; a
#' pinned tip's corner is held to 24 pixels; the arrow only above or below a wide tip, else a line), `"offset"` (a thick
#' edge and a hard offset shadow) or `"edge"` (a bar in the accent colour on the start edge, and a small triangle on
#' the edge that faces the item instead of an arrow). Give a [tip_shape()] to set its intensity or colour too. A preset
#' may carry a shape, and a shape given with it changes only that, as `gap` does; a preset given in [use_hovercraft()]
#' replaces the shape that `options(hovercraft.style = )` gives. On a phone, where a pinned tip is a sheet at the
#' bottom, and in a tip drawn in place, the box stays a card.
#'
#' @section The buttons area:
#' `r lifecycle::badge("experimental")`
#' `toolbar` is a [tip_toolbar()]: how far the buttons area (the pin button, Close and More) sits in from the tip's
#' edges, whether a chip sits behind it, whether its buttons are round, and their icons. The values a preset sets for
#' these are changed one at a time, as `gap` is. A [tip_toolbar()] given alone as `style =` means the same as
#' `tip_style(toolbar = )`.
#'
#' @section The pulse:
#' `r lifecycle::badge("experimental")`
#' `pulse` chooses how the glow around an item is drawn; the items that glow are those given `pulse = TRUE` (or a
#' look) in [tip_on()] and [tip_spec()]. Every look holds still under reduced motion, and under forced colours is
#' an outline or a mark in the system's highlight colour. The `"dot"` and `"underline"` looks draw on the item's
#' `::before`, so an item that already uses it for something else, such as the sort arrows of a table header,
#' should keep to `"glow"`, `"ring"` or `"halo"`. A preset can carry a look of its own, the engine's preset files
#' taking a `pulse` key; no preset of the package carries one yet. The nearest look wins: an item's own word,
#' then a style's `pulse` or the look of a preset, on the element nearest the item; a style beats a preset on one
#' element.
#'
#' The colour of the glow is the `pulse` role of the theme (`tip_theme(pulse = c(light = "#c026d3", dark =
#' "#f0abfc"))`, or one colour for both modes: `tip_theme(pulse = "#c026d3")`), else the accent colour of the theme or
#' the preset, else Bootstrap's primary colour. The speed of every look is the `speed` of [tip_motion()]: `"fast"`
#' makes each look take 0.6 of the time it takes by default, `"slow"` 1.8 times as long, and `"normal"` (the default)
#' leaves it. Neither the colour nor the speed is a part of `pulse =`: both come through the style's `theme` and
#' `motion`, so a tag, a page and `options(hovercraft.style)` all give them, the nearest value winning. A `delay` in
#' [tip_motion()] does not reach the pulse, whose own stagger spaces items that start together. A reader who asks for
#' less motion sees the pulse held still, at any speed.
#'
#' @section Themes on one tag:
#' A theme given to a tag sets whatever a [tip_theme()] sets: the roles `bg`, `text`, `border`, `code_bg`, `pulse`,
#' `radius`, `shadow` and `font`, and the base and blocks given with [tip_base()], [tip_font()] and [tip_box()]. CSS
#' variables given as a list of names that start with `--` reach the tip only from the page, not from a tag, because a
#' tip is drawn away from its tag.
#'
#' @param preset A preset name from [tip_presets()], `"none"` to clear an inherited preset, or `NULL` (the default) to
#'   inherit. A string with `:` or `;` is not a preset: `style` is not CSS.
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param theme A [tip_theme()] (roles, base and blocks), a [bslib::bs_theme()], a named list of roles
#'   (`list(bg = "#1b3a6b")`), a named list of CSS variables, or `NULL` (the default).
#' @param class Class names for the tip box, `""` to clear an inherited class, or `NULL` (the default) to inherit. See
#'   the section on the class.
#' @param shape How the tip box itself is drawn, or `NULL` (the default) to inherit: `"card"` (the default rounded
#'   box), `"cut"`, `"pill"`, `"offset"` or `"edge"`, or a [tip_shape()] for its intensity and colour. See the section
#'   on the shape.
#' @param pulse How the pulse of an item is drawn, or `NULL` (the default) to inherit: `"glow"` (the default
#'   look, a soft glow),
#'   `"ring"` (a ring that grows out and fades), `"halo"` (a filled band that grows out and fades), `"dot"` (a dot at
#'   the item's top end) or `"underline"` (a bright stretch along its lower edge). It turns nothing on: an item has a
#'   pulse by `pulse = TRUE` in [tip_on()] or [tip_spec()]. The nearest look wins: an item's own word, then the style
#'   or the preset that carries a look on the element nearest the item (a style beats a preset on one element); the
#'   preset `"none"` and a preset with no look say nothing, so a farther look stays. See the section on the pulse.
#' @param join How a tip joins its item (an arrow, unless the preset says otherwise): `"arrow"`, `"line"`, `"leader"`,
#'   `"curve"` or `"none"`; a [tip_join()] for its size, anchor and colour too; or `NULL` (the default) to inherit. See
#'   the section on size and motion.
#' @param motion How a tip moves: a word for how it enters, or a [tip_motion()], or `NULL` (the default) to inherit. A
#'   page that sets no motion fades its tips in and out, unless its preset enters another way.
#' @param gap The space between the tag and the tip, in pixels: a whole number from 0 to 24, or `NULL` (the default) to
#'   inherit.
#' @param max_width The widest a hint grows, in pixels: a whole number from 160 to 640, or `NULL` (the default) to
#'   inherit. It is also kept inside the window.
#' @param pin_width The widest a pinned tip grows, in pixels: a whole number from 240 to 720, or `NULL` (the default) to
#'   inherit.
#' @param toolbar The look of the buttons area, a [tip_toolbar()] (its offset, chip, rounded corners and icons), or
#'   `NULL` (the default) to inherit. See the section on the buttons area.
#'
#' @returns A `hc_style` object, to give as `style =` to [tip_on()] or [use_hovercraft()]. Its fields are
#'   internal; pass the object on.
#' @family tooltips
#' @examples
#' tip_style("sober")
#' tip_style("sober", theme = tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff")))
#' tip_style(class = "wide")
#' tip_style(class = "") # clears a class set above
#' tip_style("sober", motion = "slide", max_width = 280)
#' tip_style("modern", shape = "pill")
#' tip_style("modern", toolbar = tip_toolbar(offset = -12, chip = TRUE, rounded = TRUE))
#' tip_style(join = tip_join("curve", size = 2.5, anchor = "start"))
#' use_hovercraft(style = tip_style(motion = "fade", gap = 10))
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the **check**",
#'   style = tip_style("dense", class = "audit-tip")
#' )
#' @export
tip_style <- function(
  preset = NULL,
  ...,
  theme = NULL,
  class = NULL,
  shape = NULL,
  join = NULL,
  pulse = NULL,
  motion = NULL,
  gap = NULL,
  max_width = NULL,
  pin_width = NULL,
  toolbar = NULL
) {
  call <- rlang::current_env()
  tip_check_dots(
    ...,
    args = c(
      "preset",
      "theme",
      "class",
      "shape",
      "join",
      "pulse",
      "motion",
      "gap",
      "max_width",
      "pin_width",
      "toolbar"
    ),
    class = "hc_error_style"
  )
  preset <- tip_style_preset(preset, "preset", call)
  toolbar <- tip_style_toolbar_arg(toolbar, "toolbar", call)
  shape <- tip_style_shape_part(shape, "shape", call)
  effective_shape <- tip_shape_effective(list(preset = preset, shape = shape$type))
  tip_shape_check_intensity(effective_shape, shape$intensity, "intensity", call)
  # A theme or join given with a preset takes the roles it leaves out from that preset, so it is measured against the
  # preset's (and theme's) fill: the check made on its own, against bslib's default tip, is muffled and made again here.
  # A chip the toolbar sets (or clears) is the chip the buttons are measured on.
  assumed <- tip_preset_assumed(preset, toolbar$chip)
  theme <- withCallingHandlers(
    tip_as_theme(theme, call),
    hc_warning_contrast = function(w) if (!is.null(assumed)) invokeRestart("muffleWarning")
  )
  join <- withCallingHandlers(
    tip_style_join_part(join, "join", call),
    hc_warning_contrast = function(w) invokeRestart("muffleWarning")
  )
  if (!is.null(assumed) && !is.null(theme)) {
    tip_theme_contrast(theme, call, assumed)
  }
  if (!is.null(join$colour)) {
    tip_join_contrast(join$colour, call, type = join$type, theme = theme, assumed = assumed %||% tip_assumed)
  }
  new_tip_style(
    preset,
    theme,
    tip_style_class(class, "class", call),
    tip_style_motion(motion, "motion", call),
    tip_style_number(gap, "gap", call),
    tip_style_number(max_width, "max_width", call),
    tip_style_number(pin_width, "pin_width", call),
    toolbar,
    join$type,
    tip_style_pulse(pulse, "pulse", call),
    join$size,
    join$anchor,
    shape$type,
    shape$intensity,
    shape$colour,
    join$colour
  )
}

#' The presets
#'
#' Lists the presets the hovercraft tip engine ships, to give as `style =` to [tip_on()] and [use_hovercraft()], or as
#' the first argument of [tip_style()]. The name of a preset is stable; its values may be tuned between releases.
#'
#' @returns A data frame with one row for each preset and the columns `name`, `label` (a person's name for it), `about`
#'   (one sentence on what it is for), `shape` (the [tip_shape()] type of the preset, the engine's default shape when
#'   the preset names none) and `intensity` (the `intensity` of [tip_shape()] that gives the shape size the preset
#'   sets: `0` when it sets none, `NA` for `"card"`, which has no size).
#' @family tooltips
#' @examples
#' tip_presets()
#' @export
tip_presets <- function() {
  names <- tip_preset_names()
  files <- lapply(names, tip_preset_file)
  data.frame(
    name = names,
    label = vapply(files, function(file) file$label, ""),
    about = vapply(files, function(file) file$about, ""),
    shape = vapply(files, tip_preset_shape, ""),
    intensity = vapply(files, tip_preset_intensity, 0),
    stringsAsFactors = FALSE
  )
}

# Every accepted form of `style =` as one object: NULL, a preset name, a tip_style(), or one part of a style, read as
# tip_style(<part>) (for now a tip_theme() or a bslib theme). A bare list is not taken: it is ambiguous once a style has
# more parts than a theme.
tip_as_style <- function(x, arg = "style", call = rlang::caller_env()) {
  if (is.null(x) || inherits(x, "hc_style")) {
    return(x)
  }
  if (inherits(x, "hc_motion")) {
    return(new_tip_style(motion = tip_style_motion(x, arg, call)))
  }
  if (inherits(x, "hc_toolbar")) {
    return(new_tip_style(toolbar = x))
  }
  if (inherits(x, "hc_join")) {
    return(new_tip_style(join = x$type, join_size = x$size, join_anchor = x$anchor, join_colour = x$colour))
  }
  if (inherits(x, "hc_shape")) {
    return(new_tip_style(shape = x$type, shape_intensity = x$intensity, shape_colour = x$colour))
  }
  if (inherits(x, c("hc_tip_theme", "bs_theme"))) {
    return(new_tip_style(theme = tip_as_theme(x, call)))
  }
  if (is.character(x) && !inherits(x, "AsIs")) {
    return(new_tip_style(preset = tip_style_preset(x, arg, call)))
  }
  hint <- if (is.list(x) && !is.object(x)) {
    "A list is not taken here: give {.fn tip_theme} the roles, or {.code tip_style(theme = list(...))}."
  } else {
    "It takes {.code NULL}, a preset name, a {.fn tip_style}, or one part of a style such as a {.fn tip_theme}."
  }
  tip_style_abort(c("{.arg {arg}} is not a style: {.obj_type_friendly {x}}.", i = hint), call = call)
}

# The tag marker a tag's theme is scoped to, and the hash of the theme that names it.
tip_theme_attribute <- function() paste0("data-", tip_names()$prefix, "-theme")

# The size and motion settings as CSS variables on `scope`, which the engine reads from the page or from the tag, as it
# reads a theme: the variable is `--<prefix>-tip-<name>`, with the name the engine's preset field maps to. A number is
# in px. NULL settings write nothing, so a tag that sets only `gap` keeps the page's `motion`.
tip_size_css <- function(style, scope) {
  values <- tip_size_values(style)
  if (!length(values)) {
    return("")
  }
  prefix <- sub("^data-", "", tip_names()$attribute)
  lines <- sprintf("  --%s-%s: %s;", prefix, names(values), unlist(values))
  sprintf("%s {\n%s\n}\n", scope, paste(lines, collapse = "\n"))
}

# The values of those variables, named by the engine's setting name (`gap`, `buttons-offset`).
tip_size_values <- function(style) {
  set <- Filter(Negate(is.null), style[tip_size_fields])
  set$motion <- NULL
  # What is left are the whole-number settings (`gap`, `max_width`, `pin_width`), in pixels.
  values <- lapply(set, function(value) paste0(value, "px"))
  names(values) <- vapply(names(set), function(name) tip_size_field(name)$maps_to, "")
  # A motion has two variables: how a tip enters (`initial` for a word CSS does not carry, so that a motion set farther
  # out in CSS gives way to the attribute) and the delay before a hint.
  if (!is.null(style$motion)) {
    words <- tip_motion_css_words()
    values[[tip_size_field("motion")$maps_to]] <- if (style$motion %in% words) style$motion else "initial"
  }
  if (!is.null(style$moves$delay)) {
    values[[tip_size_field("delay")$maps_to]] <- paste0(style$moves$delay, "ms")
  }
  c(values, tip_toolbar_values(style$buttons), tip_join_values(style), tip_shape_values(style))
}

# The colours a style keeps beside its theme, each written to the base role of the same name.
tip_style_colours <- c("shape_colour", "join_colour")

# A style's theme for CSS emission, with its shape and join colours placed in their base roles, so light, dark and
# system modes all share one emitter, without changing `style$theme`. A colour set on the same style beats a raw CSS
# variable token for its role (`--<prefix>-tip-join-colour`).
tip_style_theme_for_css <- function(style) {
  theme <- style$theme
  colours <- Filter(Negate(is.null), unclass(style)[tip_style_colours])
  if (!length(colours)) {
    return(theme)
  }
  theme <- theme %||% new_tip_theme()
  base <- unclass(theme$base %||% list())
  base[names(colours)] <- colours
  theme$base <- new_tip_part(base, "base")
  for (field in names(colours)) {
    theme$tokens[[tip_part_var(NULL, field)]] <- NULL
  }
  if (!length(theme$tokens)) {
    theme$tokens <- list()
  }
  theme
}

# A page's style: its theme as CSS on `body`, its preset and class as the engine's own attributes on the page, and its
# icons, all set by the runtime script from data. The engine reads a preset from the attribute before its settings. Its
# own dependency, not part of the engine's, so that the plain engine dependency every tag attaches can never replace it,
# with the dependencies of the icon tags after it. NULL when the style sets nothing.
tip_style_page <- function(style, name = "hc-style", layer = NULL, under = NULL) {
  reset <- tip_style_resets(style, under)
  theme <- tip_style_theme_for_css(style)
  css <- paste0(
    if (is.null(theme)) "" else tip_theme_css(theme, "body"),
    tip_size_css(style, "body"),
    tip_reset_css(reset$variables, "body")
  )
  if (!is.null(layer) && nzchar(css)) {
    css <- paste0("@layer ", layer, " {\n", css, "}\n")
  }
  set <- c(
    stats::setNames(list(style$preset), tip_attribute("preset")),
    stats::setNames(list(style$class), tip_attribute("class")),
    stats::setNames(list(style$join), tip_attribute("join")),
    stats::setNames(list(style$pulse), tip_pulse_look_attribute()),
    stats::setNames(list(style$moves$speed), tip_pulse_speed_attribute())
  )
  set <- Filter(Negate(is.null), set)
  # The page's call beats the option: a preset of the page that carries a look, or a speed, of the pulse clears the
  # one the option gave.
  carried <- function(given, presets) is.null(given) && !is.null(presets[[style$preset %||% ""]])
  clear <- unique(c(
    if (length(reset$attributes)) as.list(reset$attributes),
    if (carried(style$pulse, tip_pulse_preset_looks())) list(tip_pulse_look_attribute()),
    if (carried(style$moves$speed, tip_pulse_preset_speeds())) list(tip_pulse_speed_attribute())
  ))
  ops <- c(
    if (length(set) || length(clear)) list(list(op = "page", attributes = set, clear = clear)),
    if (!is.null(style$icons)) list(list(op = "icons", icons = style$icons$html)),
    if (!is.null(tip_motion_data(tip_style_moving(style)))) {
      list(list(op = "motion", motion = tip_motion_data(tip_style_moving(style))))
    }
  )
  if (!nzchar(css) && !length(ops)) {
    return(NULL)
  }
  c(list(tip_gen_dependency(name, css, ops)), style$icons$dependencies)
}

# What the page's preset replaces of the option's style. The option and the page both write on body, where the engine
# lets a setting beat a preset; but the page's call beats the option, and a preset given on the page is its whole look,
# as a preset on a nearer element would be. So a setting the option sets and the page leaves out is cleared when the
# page gives a preset: every variable whose setting a preset also carries (the engine's preset fields with a `preset`
# channel), every variable of the option's theme (its colours, corner, font and blocks, which a preset carries as its
# light, dark and blocks), and the join's type, the motion and the icons, which the engine takes from attributes on the
# page's root, with the pulse's look and speed, which hovercraft's pulse layer reads from there.
tip_style_resets <- function(style, under) {
  if (is.null(under) || !isTRUE(style$preset %in% tip_preset_names())) {
    return(list())
  }
  carried <- Filter(function(field) "preset" %in% unlist(field$channels), tip_contract()$presets_fields$fields)
  sizes <- setdiff(names(tip_size_values(under)), names(tip_size_values(style)))
  tip <- paste0(sub("^data-", "", tip_names()$attribute), "-")
  list(
    variables = c(
      paste0(tip, intersect(sizes, unlist(lapply(carried, `[[`, "maps_to")))),
      setdiff(tip_theme_variables(tip_style_theme_for_css(under)), tip_theme_variables(tip_style_theme_for_css(style)))
    ),
    attributes = c(
      if (is.null(style$join) && !is.null(under$join)) tip_attribute("join"),
      if (!is.null(tip_motion_data(tip_style_moving(under)))) tip_motion_attribute(),
      if (!is.null(under$icons)) tip_icons_attribute(),
      if (is.null(style$pulse) && !is.null(under$pulse)) tip_pulse_look_attribute(),
      if (is.null(style$moves$speed) && !is.null(under$moves$speed)) tip_pulse_speed_attribute()
    )
  )
}

# The variables a theme writes, in light and dark alike, without their leading `--`: the engine's
# (`hc-tip-bg`) and hovercraft's own (`hc-badge-own-bg`, which inst/runtime/status.css reads).
tip_theme_variables <- function(theme) {
  if (is.null(theme)) {
    return(character())
  }
  css <- tip_theme_css(theme, "body")
  found <- regmatches(css, gregexpr(paste0("--", tip_names()$prefix, "-[a-z0-9-]+(?=:)"), css, perl = TRUE))[[1]]
  unique(substring(found, 3L))
}

# The engine's setting names among `variables`: those of its own prefix, without it (`bg`, `code-size`).
tip_setting_names <- function(variables) {
  tip <- paste0("^", sub("^data-", "", tip_names()$attribute), "-")
  sub(tip, "", grep(tip, variables, value = TRUE))
}

# The CSS that clears the option's variables (named without their `--`): `initial` makes a custom property hold no
# value, so the engine reads the preset's.
tip_reset_css <- function(variables, scope) {
  if (!length(variables)) {
    return("")
  }
  sprintf("%s {\n%s\n}\n", scope, paste(sprintf("  --%s: initial;", variables), collapse = "\n"))
}

# `options(hovercraft.style = )`: a style for every page, read when a tag is built, as reactable reads
# `options(reactable.theme)`. It takes what `style =` takes and is written on body, as use_hovercraft(style =) is, under
# a dependency name of its own: htmltools keeps one dependency for each name, and the option's must come before the
# page's (see tip_style_option_dependencies()), so the page's call wins, part by part. Its CSS is in a cascade layer as
# well: the page's plain `body` rule must beat the option's dark-mode rules, whose selectors are more specific, and any
# rule outside a layer beats one inside. The value is checked once for each value, so a contrast warning comes once
# and not for every tag; an option set back to NULL forgets it.
tip_style_cache <- new.env(parent = emptyenv())

tip_style_option <- function(call = rlang::caller_env()) {
  x <- getOption("hovercraft.style")
  if (is.null(x)) {
    tip_style_cache$key <- NULL
    tip_style_cache$style <- NULL
    tip_style_cache$given <- NULL
    return(NULL)
  }
  key <- rlang::hash(x)
  if (!identical(tip_style_cache$key, key)) {
    style <- tip_as_style(x, "options(hovercraft.style)", call)
    tip_style_cache$given <- style
    tip_style_cache$style <- if (!is.null(style)) {
      tip_style_page(style, "hc-style-option", layer = "hc-style-option")
    }
    tip_style_cache$key <- key
  }
  tip_style_cache$style
}

# The option's style itself, as tip_as_style() reads it, or NULL when it is not set.
tip_style_option_given <- function(call = rlang::caller_env()) {
  tip_style_option(call)
  tip_style_cache$given
}

# The option's dependencies, none when it is not set, to put right after the engine's.
tip_style_option_dependencies <- function(call = rlang::caller_env()) {
  tip_style_option(call) %||% list()
}

# A style given to one tag, one tip or one table target cannot hold a list of CSS variables: a tip is drawn away from
# its tag, so only the page's variables reach it.
tip_check_style_tokens <- function(style, call = rlang::caller_env()) {
  if (length(style$theme$tokens)) {
    tip_abort(
      c(
        "A style given to one tag cannot hold a list of CSS variables: {.val {names(style$theme$tokens)}}.",
        i = "Give {.fn tip_theme} roles instead, such as {.code tip_theme(light = list(radius = 8))}.",
        i = "A list of CSS variables is for the whole page: give it to {.fn use_hovercraft}."
      ),
      class = "hc_error_style",
      call = call
    )
  }
  invisible()
}

# A tag's style: the attributes to write on the tag, and the dependencies they need. The preset and class are the
# engine's attributes; a theme is a marker on the tag, named by a hash of the theme, with its CSS in a dependency of
# that name, so two tags with one theme share it.
tip_style_tag <- function(style, call = rlang::caller_env()) {
  attribs <- list()
  deps <- list()
  if (is.null(style)) {
    return(list(attribs = attribs, deps = deps))
  }
  tip_check_style_tokens(style, call)
  attribs[[tip_attribute("preset")]] <- style$preset
  attribs[[tip_attribute("class")]] <- style$class
  attribs[[tip_attribute("join")]] <- style$join
  attribs[[tip_pulse_look_attribute()]] <- style$pulse
  attribs[[tip_pulse_speed_attribute()]] <- style$moves$speed
  if (!is.null(tip_motion_data(tip_style_moving(style)))) {
    attribs[[tip_motion_attribute()]] <- tip_json(tip_motion_data(tip_style_moving(style)))
  }
  if (!is.null(style$icons)) {
    attribs[[tip_icons_attribute()]] <- tip_json(style$icons$html)
    deps <- style$icons$dependencies
  }
  # A tag's theme and its size and motion settings share one marker, named by a hash of them all.
  theme <- tip_style_theme_for_css(style)
  set <- list(theme = theme, size = style[tip_size_fields])
  set$size$moves <- style$moves
  set$size$buttons <- style$buttons
  set$size$shape <- style$shape
  if (!is.null(style$shape_intensity)) {
    set$size$shape_intensity <- style$shape_intensity
  }
  if (!is.null(style$shape_colour)) {
    set$size$shape_colour <- style$shape_colour
  }
  joined <- Filter(Negate(is.null), style[c("join_size", "join_anchor", "join_colour")])
  if (length(joined)) {
    set$size$join <- joined
  }
  if (!is.null(theme) || any(lengths(set$size))) {
    hash <- substr(rlang::hash(set), 1L, 12L)
    marker <- tip_theme_attribute()
    scope <- sprintf("[%s=\"%s\"]", marker, hash)
    css <- paste0(if (is.null(theme)) "" else tip_theme_css(theme, scope), tip_size_css(style, scope))
    if (nzchar(css)) {
      attribs[[marker]] <- hash
      # What the rule sets, by the engine's setting names: the engine counts a marked value as set on this tag, though
      # it equals the page's, so it beats the tag's own preset.
      attribs[[tip_attribute("set")]] <- paste(
        unique(c(names(tip_size_values(style)), tip_setting_names(tip_theme_variables(theme)))),
        collapse = " "
      )
      deps <- c(deps, list(tip_gen_dependency(paste0("hc-theme-", hash), css)))
    }
  }
  list(attribs = attribs, deps = deps)
}

# A style's shape as printed: the plain word, or a tip_shape() when it carries an intensity or a colour.
tip_style_shape_shown <- function(style) {
  if (is.null(style$shape_intensity) && is.null(style$shape_colour)) {
    return(encodeString(style$shape, quote = "\""))
  }
  format(new_tip_shape(style$shape, style$shape_intensity, style$shape_colour))
}

# A style's join as printed: the plain word, or a tip_join() when it carries a size, an anchor or a colour.
tip_style_join_shown <- function(style) {
  if (is.null(style$join_size) && is.null(style$join_anchor) && is.null(style$join_colour)) {
    return(encodeString(style$join, quote = "\""))
  }
  format(new_tip_join(style$join, style$join_size, style$join_anchor, style$join_colour))
}

# A style's motion as printed: the short word where only the entrance is set.
tip_motion_shown <- function(motion) {
  if (identical(names(motion), "enter")) encodeString(motion$enter, quote = "\"") else format(motion)
}

# The icons as the code that gives them again: each as htmltools::HTML() of what it draws.
tip_icons_shown <- function(html) {
  code <- vapply(html, function(icon) paste0("htmltools::HTML(", encodeString(icon, quote = "\""), ")"), "")
  paste0(names(html), " = ", code, collapse = ", ")
}

#' @export
format.hc_style <- function(x, ...) {
  args <- c(
    if (!is.null(x$preset)) encodeString(x$preset, quote = "\""),
    if (!is.null(x$theme)) paste0("theme = ", format(x$theme)),
    if (!is.null(x$class)) paste0("class = ", encodeString(x$class, quote = "\"")),
    if (!is.null(x$shape) || !is.null(x$shape_intensity) || !is.null(x$shape_colour)) {
      paste0("shape = ", tip_style_shape_shown(x))
    },
    if (!is.null(x$join) || !is.null(x$join_size) || !is.null(x$join_anchor) || !is.null(x$join_colour)) {
      paste0("join = ", tip_style_join_shown(x))
    },
    if (!is.null(x$pulse)) paste0("pulse = ", encodeString(x$pulse, quote = "\"")),
    if (!is.null(tip_style_moving(x))) paste0("motion = ", tip_motion_shown(tip_style_moving(x))),
    if (!is.null(x$gap)) paste0("gap = ", x$gap),
    if (!is.null(x$max_width)) paste0("max_width = ", x$max_width),
    if (!is.null(x$pin_width)) paste0("pin_width = ", x$pin_width),
    if (!is.null(tip_style_toolbar(x))) paste0("toolbar = ", format(tip_style_toolbar(x)))
  )
  paste0("tip_style(", paste(args, collapse = ", "), ")")
}

#' @export
print.hc_style <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
