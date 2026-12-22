# The parts of a tip a theme can style one by one: the base (the whole tip and the colours its parts share) and the
# blocks (the title, a field's label, a code block...). Three helpers build them: tip_base(), tip_font() for a block of
# words and tip_box() for a block with a box. Each helper keeps the values it was given in their R form (`case =
# "upper"`, `tracking = 0.05`) so that its own readers take them again; they become CSS only when the theme is written.

# The one table of names: each block and the helper that styles it, and each property with the helpers that take it,
# its CSS suffix and the kind of value it takes. The variable is `--<prefix>-tip-<suffix>` for the base and
# `--<prefix>-tip-<block>-<suffix>` for a block. The blocks are the engine's (`theme$blocks` of its page contract): its
# kind is the helper, and `words` and `on` say where a block's words and fill fall back, for the contrast check (its
# `ink_falls_to`, a shared colour of the base, and its `inside`, the block drawn behind it). The properties are R's own
# names for the engine's suffixes: `only` names the blocks a property is for; `contrast` marks a shared colour measured
# on the tip's fill. A base role no helper takes (no `helpers`) is set by its own style part, such as tip_shape(colour =
# ) or tip_join(colour = ), and written on the base. test-engine.R holds them to the contract.
theme_blocks <- function() {
  lapply(engine_contract()$theme$blocks, function(block) {
    Filter(Negate(is.null), list(helper = block$kind, words = block$ink_falls_to, on = block$inside))
  })
}

part_props <- list(
  fill = list(helpers = c("rect", "base"), suffix = "bg", kind = "colour"),
  colour = list(helpers = c("font", "rect", "base"), suffix = "ink", kind = "colour"),
  border = list(helpers = c("rect", "base"), suffix = "line", kind = "colour"),
  family = list(helpers = c("font", "base"), suffix = "font", kind = "family"),
  size = list(helpers = c("font", "base"), suffix = "size", base_suffix = "font-size", kind = "size"),
  weight = list(helpers = "font", suffix = "weight", kind = "weight"),
  style = list(helpers = "font", suffix = "style", kind = "style"),
  case = list(helpers = "font", suffix = "case", kind = "case"),
  tracking = list(helpers = "font", suffix = "tracking", kind = "tracking"),
  lineheight = list(helpers = "font", suffix = "lineheight", kind = "lineheight"),
  radius = list(helpers = c("rect", "base"), suffix = "radius", kind = "radius"),
  padding = list(helpers = "rect", suffix = "pad", kind = "length"),
  space = list(helpers = "base", suffix = "space", kind = "length"),
  shadow = list(helpers = "base", suffix = "shadow", kind = "shadow"),
  bleed = list(helpers = "rect", suffix = "bleed", kind = "flag", only = "heading"),
  muted = list(helpers = "base", suffix = "muted", kind = "colour", contrast = TRUE),
  link = list(helpers = "base", suffix = "link", kind = "colour", contrast = TRUE),
  accent = list(helpers = "base", suffix = "accent", kind = "colour", contrast = TRUE),
  focus = list(helpers = "base", suffix = "focus", kind = "colour"),
  shape_colour = list(helpers = character(), suffix = "shape-colour", kind = "colour"),
  join_colour = list(helpers = character(), suffix = "join-colour", kind = "colour")
)

# The S3 class of each helper's object.
part_class <- c(base = "hc_base", font = "hc_font", rect = "hc_box")
part_fn <- c(base = "tip_base", font = "tip_font", rect = "tip_box")

# The properties a helper takes, in the table's order.
helper_props <- function(helper) {
  names(Filter(function(prop) helper %in% prop$helpers, part_props))
}

# The variable a property writes, for the base (`block` NULL) or for a block.
part_var <- function(block, prop) {
  info <- part_props[[prop]]
  suffix <- if (is.null(block)) info$base_suffix %||% info$suffix else paste0(block, "-", info$suffix)
  paste0("--", engine_names()$prefix, "-tip-", suffix)
}

# The arguments of a function, for the message of check_dots().
formal_names <- function(fn) setdiff(names(formals(fn)), "...")

# ---- Values ----------------------------------------------------------------------------------------------------------

# Whether a value is one finite number.
is_number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)

# A number as CSS writes it, never in scientific notation.
number_css <- function(x) format(as.numeric(x), scientific = FALSE, trim = TRUE)

# A number with a unit, as list(number, unit), or NULL.
split_unit <- function(x, units) {
  if (!checkmate::test_string(x)) {
    return(NULL)
  }
  # A point needs a digit after it: CSS drops `14.px`.
  pattern <- paste0("^([0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(", paste(units, collapse = "|"), ")$")
  match <- regmatches(x, regexec(pattern, x))[[1]]
  if (!length(match)) NULL else list(number = as.numeric(match[[2]]), unit = match[[3]])
}

# A colour, or a light and dark pair: c(light = , dark = ) with the modes that are given. Three unnamed numbers are one
# colour, as a role takes; a pair is text.
read_colour <- function(x) {
  if (is.null(names(x)) || !any(nzchar(names(x)))) {
    one <- length(x) == 1L || (is.numeric(x) && length(x) == 3L)
    got <- if (one) css_colour(x)
    return(if (is.null(got)) NULL else c(light = got))
  }
  modes <- ifelse(names(x) == "", "light", names(x))
  if (!is.character(x) || length(x) > 2L || !all(modes %in% c("light", "dark")) || anyDuplicated(modes)) {
    return(NULL)
  }
  got <- lapply(seq_along(x), function(i) css_colour(x[[i]]))
  if (any(vapply(got, is.null, NA))) {
    return(NULL)
  }
  out <- stats::setNames(unlist(got), modes)
  out[intersect(c("light", "dark"), modes)]
}

# Text of whole digits is pixels, as a number is: htmltools::validateCssUnit() says so (shiny re-exports it), and it
# refuses what is not a CSS length. What it takes beyond hovercraft's units (a keyword, calc()) is refused by the
# readers that follow; its error is caught here, and the reader's own classed error says what the argument takes.
bare_pixels <- function(x) {
  if (!isTRUE(checkmate::check_string(x)) || is_var(x)) {
    return(x)
  }
  # Whole digits are written here, since validateCssUnit() turns a long one into a number (1e+05px).
  if (grepl("^[0-9]+$", x)) {
    return(paste0(sub("^0+(?=[0-9])", "", x, perl = TRUE), "px"))
  }
  tryCatch(htmltools::validateCssUnit(x), error = function(e) x)
}

# The engine's rule for a theme property, from its page contract (`theme$props`): its units and its range.
theme_prop <- function(name) engine_contract()$theme$props[[name]]

# A size: pixels in the rule's `px` range, or em and rem in its `relative` range.
read_size <- function(x) {
  rule <- theme_prop("size")
  px <- unlist(rule$px)
  x <- bare_pixels(x)
  if (is_var(x)) {
    return(css_var(x))
  }
  if (is_number(x)) {
    return(if (x >= px[[1]] && x <= px[[2]]) paste0(number_css(x), "px"))
  }
  got <- split_unit(x, unlist(rule$units))
  if (is.null(got)) {
    return(NULL)
  }
  range <- if (got$unit == "px") px else unlist(rule$relative)
  if (got$number >= range[[1]] && got$number <= range[[2]]) x
}

# A length: pixels from 0 up, or text with a unit.
read_length <- function(x, units = unlist(theme_prop("pad")$units)) {
  x <- bare_pixels(x)
  if (is_var(x)) {
    return(css_var(x))
  }
  if (is_number(x)) {
    return(if (x >= 0) paste0(number_css(x), "px"))
  }
  if (!is.null(split_unit(x, units))) x
}

# A font weight the contract takes.
read_weight <- function(x) {
  rule <- theme_prop("weight")
  if (is_number(x)) {
    return(if (x %in% seq(rule$min, rule$max, by = rule$step)) as.numeric(x))
  }
  if (checkmate::test_choice(x, unlist(rule$words))) x
}

# One of the given words.
read_choice <- function(x, choices) {
  if (checkmate::test_choice(x, choices)) x
}

# A number inside a range.
read_range <- function(x, lower, upper) {
  if (is_number(x) && x >= lower && x <= upper) as.numeric(x)
}

# A CSS `var()`, or plain CSS text.
read_text <- function(x) {
  if (is_var(x)) css_var(x) else css_text(x)
}

# TRUE or FALSE.
read_flag <- function(x) {
  if (checkmate::test_flag(x)) x
}

# The CSS words for `case`.
case_css <- c(upper = "uppercase", lower = "lowercase", title = "capitalize", none = "none")

safe_text <- "(letters, digits, spaces and , . ' \" ( ) # % _ + * - only)"

# Each kind of value: its reader, by name, with any more arguments it takes (the reader gives the stored value, or NULL
# when the value is not one), and what it takes, for errors. A reader is named, not held, so that the function called
# is the namespace's own. The units, ranges and words are the engine's rules (`theme$props`); a radius also takes `%`,
# which the engine draws.
value_kinds <- function() {
  props <- engine_contract()$theme$props
  vals <- function(x) paste0("{.val ", x, "}")
  either <- function(x) paste0(paste(vals(x[-length(x)]), collapse = ", "), " or ", vals(x[[length(x)]]))
  size <- props$size
  units <- unlist(size$units)
  lengths <- unlist(props$pad$units)
  weight <- props$weight
  between <- function(rule) paste(rule$min, "to", rule$max)
  list(
    colour = list(
      read = "read_colour",
      takes = paste(
        "a colour name, hex, {.code rgb()} or {.code rgba()} text, three numbers from 0 to 255, or a CSS variable;",
        "or a light and dark pair such as {.code c(light = \"#0f766e\", dark = \"#5eead4\")}"
      )
    ),
    size = list(
      read = "read_size",
      takes = paste0(
        "a number of pixels from ",
        size$px[[1]],
        " to ",
        size$px[[2]],
        " (text of whole digits is pixels too), ",
        "text with a unit, ",
        vals(units[[1]]),
        " (",
        size$px[[1]],
        " to ",
        size$px[[2]],
        "), ",
        either(units[-1]),
        " (",
        size$relative[[1]],
        " to ",
        size$relative[[2]],
        "), such as {.val 14px} or ",
        "{.val 0.85em}, or a CSS variable"
      )
    ),
    length = list(
      read = "read_length",
      takes = paste0(
        "a number of pixels from 0 up (text of whole digits is pixels too), text with a unit, ",
        either(lengths),
        ", or a CSS variable"
      )
    ),
    radius = list(
      read = "read_length",
      with = list(c(lengths, "%")),
      takes = paste0(
        "a number of pixels from 0 up (text of whole digits is pixels too), text with a unit, ",
        either(c(lengths, "%")),
        ", or a CSS variable"
      )
    ),
    weight = list(
      read = "read_weight",
      takes = paste0(
        "a number from ",
        between(weight),
        " in steps of ",
        weight$step,
        ", or ",
        either(unlist(weight$words))
      )
    ),
    style = list(
      read = "read_choice",
      with = list(unlist(props$style$words)),
      takes = either(unlist(props$style$words))
    ),
    case = list(
      read = "read_choice",
      with = list(names(case_css)),
      takes = either(names(case_css))
    ),
    tracking = list(
      read = "read_range",
      with = list(props$tracking$min, props$tracking$max),
      takes = paste("a number of em from", between(props$tracking))
    ),
    lineheight = list(
      read = "read_range",
      with = list(props$lineheight$min, props$lineheight$max),
      takes = paste("a number from", between(props$lineheight))
    ),
    family = list(
      read = "read_text",
      takes = paste("CSS {.code font-family} text", safe_text, "or a CSS variable")
    ),
    shadow = list(
      read = "read_text",
      takes = paste("CSS {.code box-shadow} text or {.val none}", safe_text, "or a CSS variable")
    ),
    flag = list(read = "read_flag", takes = "{.code TRUE} or {.code FALSE}")
  )
}

# A stored colour in a mode: dark falls back to light. NULL when the mode has none.
mode_colour <- function(value, mode) {
  pick <- if (mode == "dark" && "dark" %in% names(value)) "dark" else "light"
  if (pick %in% names(value)) unname(value[[pick]])
}

# A stored value as CSS, in a mode.
value_css <- function(value, kind, mode) {
  switch(
    kind,
    colour = mode_colour(value, mode),
    weight = if (is.numeric(value)) number_css(value) else value,
    case = case_css[[value]],
    tracking = paste0(number_css(value), "em"),
    lineheight = number_css(value),
    flag = if (value) "1" else "0",
    value
  )
}

# One property of a theme part, read by its kind.
read_prop <- function(value, prop, call) {
  kind <- value_kinds()[[part_props[[prop]]$kind]]
  got <- do.call(kind$read, c(list(value), kind$with))
  if (is.null(got)) {
    theme_abort(
      c(
        "{.arg {prop}} is not valid: {.code {paste(deparse(value), collapse = ' ')}}.",
        i = paste0("It takes ", kind$takes, ".")
      ),
      call = call
    )
  }
  got
}

# ---- The helpers -----------------------------------------------------------------------------------------------------

# `colour` or `color`, refused when both are given.
colour_alias <- function(colour, color, call) {
  if (!is.null(colour) && !is.null(color)) {
    theme_abort(
      c("{.arg colour} and {.arg color} are both given.", i = "They are the same argument: give one."),
      call = call
    )
  }
  colour %||% color
}

# The object `tip_base()`, `tip_box()` and `tip_font()` return.
new_tip_part <- function(values, helper) {
  structure(values, class = part_class[[helper]])
}

# Builds a helper's object from the arguments in its frame `env`.
part_build <- function(helper, env, ...) {
  call <- env
  check_dots(
    ...,
    args = formal_names(sys.function(sys.parent())),
    class = "hc_error_theme",
    call = call
  )
  colour <- colour_alias(env$colour, env$color, call)
  props <- helper_props(helper)
  given <- lapply(props, function(prop) if (prop == "colour") colour else env[[prop]])
  names(given) <- props
  given <- Filter(Negate(is.null), given)
  values <- Map(function(value, prop) read_prop(value, prop, call), given, names(given))
  if (helper == "rect" && !is.null(env$font)) {
    font <- box_font(env$font, values, call)
    # A tip_font() given nothing sets nothing.
    if (length(font)) {
      values$font <- font
    }
  }
  new_tip_part(values, helper)
}

# A rect's `font =`: only a tip_font(), and none of the properties the rect sets itself.
box_font <- function(font, values, call) {
  if (!inherits(font, part_class[["font"]])) {
    theme_abort(
      c("{.arg font} takes a {.fn tip_font}.", i = "Give {.code font = tip_font(family = \"Menlo, monospace\")}."),
      call = call
    )
  }
  both <- intersect(names(values), names(font))
  if (length(both)) {
    theme_abort(
      c(
        "{.arg {both[[1]]}} is given twice: in {.fn tip_box} and in its {.code font = tip_font()}.",
        i = "Give it once."
      ),
      call = call
    )
  }
  font
}

#' Style each part of a tip
#'
#' `r lifecycle::badge("experimental")`
#' Three helpers for [tip_theme()]. `tip_base()` styles the whole tip and sets the colours its parts share.
#' `tip_font()` styles a block of words: a template's kicker, title and meta, its text, field labels and values, and its
#' foot. `tip_box()`
#' styles a block with a box: the heading, a badge, a code block, an output, the More button and the tip's buttons.
#' Give them to [tip_theme()]: `tip_theme(base = tip_base(...), title = tip_font(...), code = tip_box(...))`. A
#' property left out keeps what the tip has without it: the value the page or the preset gives for the base, and the
#' tip's own look for a block.
#'
#' A colour is a colour name, hex, [grDevices::rgb()] output, `"rgba(0, 0, 0, 0.8)"` text, three numbers from 0 to
#' 255, or a CSS variable such as `"--team-blue"`. For a different colour in dark mode, give a pair:
#' `c(light = "#0f766e", dark = "#5eead4")`. A colour with no dark one is used in dark mode too, so a fill given as a
#' pair needs words that read on both of its colours.
#'
#' A bare number, or text of whole digits, is a number of pixels. Other text carries its unit: `"14px"`,
#'   `"0.85em"` or `"1rem"`. `1em` is the size of
#' the text around the block, which for most blocks is the tip's text size; in `tip_base(size = )` it is the page's
#' text size. `rem` is the page's root text size everywhere.
#'
#' The colours of a block fall back to the base. `muted` is the words of the kicker, the meta line, a field's label and
#' the foot, `accent` the words of the More button and of the tip's buttons, and the title takes the heading's words
#' when it has none of its own; a heading that sets its own words gives them to the kicker and meta line.
#' [tip_theme()] measures them for contrast; see its section on contrast warnings.
#'
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param fill The fill behind the words: a colour, or a light and dark pair.
#' @param colour,color The colour of the words and icons: a colour, or a light and dark pair. `color` is the same
#'   argument; give one.
#' @param border The colour of the edge: a colour, or a light and dark pair.
#' @param family The typeface: CSS `font-family` text such as `"Georgia, serif"`, or a CSS variable.
#' @param size The size of the words: a number of pixels from 12 to 40 (as a number or as text of whole digits), or
#'   text such as `"14px"` (12 to 40),
#'   `"0.85em"` or `"1rem"` (0.5 to 3), or a CSS variable. Words are drawn at 12 pixels at least, so a small `em` or
#'   `rem` size may be drawn larger.
#' @param radius The corner: a number of pixels (as a number or as text of whole digits), text with `px`, `em`, `rem` or
#'   `%`, or a CSS variable.
#' @param shadow The tip's shadow: CSS `box-shadow` text, `"none"`, or a CSS variable.
#' @param space The space inside the tip: a number of pixels (as a number or as text of whole digits), text with `px`,
#'   `em` or `rem`, or a CSS variable.
#' @param muted,link,accent,focus Colours the blocks share: `muted` for quiet words (the kicker, the meta line, a
#'   field's label, the foot),
#'   `link` for links, `accent` for the More button and the tip's buttons, `focus` for the ring around what has the
#'   keyboard's focus.
#' @param weight How bold: a number from 100 to 900 in steps of 100, or `"normal"` or `"bold"`.
#' @param style `"normal"` or `"italic"`.
#' @param case `"upper"`, `"lower"`, `"title"` (each word starts with a capital) or `"none"`.
#' @param tracking The space between letters, in em: a number from -0.05 to 0.3.
#' @param lineheight The height of a line, as a multiple of the text size: a number from 1 to 2.
#' @param padding The space inside the box: a number of pixels (as a number or as text of whole digits), text with `px`,
#'   `em` or `rem`, or a CSS variable. Every
#'   length is one value, for all four sides or corners.
#' @param bleed For the `heading` block only: `TRUE` takes its fill to the tip's edges, as a band. The corner buttons
#'   then sit on the band, and their words are measured on its fill unless `buttons` sets a fill of its own.
#' @param font The words in the box: a `tip_font()`. When the box sets `colour`, the font cannot set it again.
#'
#' @returns `tip_base()` a `hc_base` object, `tip_font()` a `hc_font` object and `tip_box()` a
#'   `hc_box` object, to give to [tip_theme()]. Their fields are internal.
#' @family tooltips
#' @examples
#' tip_base(
#'   fill = c(light = "#ffffff", dark = "#1e293b"),
#'   colour = c(light = "#0f172a", dark = "#f1f5f9"),
#'   size = 14
#' )
#' tip_font(weight = 700, case = "upper", tracking = 0.05)
#' tip_box(fill = "#f1f5f9", radius = 4, font = tip_font(family = "Menlo, monospace"))
#' tip_theme(
#'   base = tip_base(fill = "#ffffff", colour = "#0f172a", muted = "#475569", radius = 8),
#'   heading = tip_box(fill = "#0f766e", colour = "#ffffff", bleed = TRUE),
#'   title = tip_font(weight = 700, colour = "#ffffff"),
#'   label = tip_font(case = "upper", size = "0.8em"),
#'   # The corner buttons sit on the band: a fill of their own keeps them readable there.
#'   buttons = tip_box(fill = "#ffffff", border = "#0f766e")
#' )
#' @export
tip_base <- function(
  ...,
  fill = NULL,
  colour = NULL,
  border = NULL,
  family = NULL,
  size = NULL,
  radius = NULL,
  shadow = NULL,
  space = NULL,
  muted = NULL,
  link = NULL,
  accent = NULL,
  focus = NULL,
  color = NULL
) {
  part_build("base", rlang::current_env(), ...)
}

#' @rdname tip_base
#' @export
tip_font <- function(
  ...,
  family = NULL,
  size = NULL,
  weight = NULL,
  colour = NULL,
  style = NULL,
  case = NULL,
  tracking = NULL,
  lineheight = NULL,
  color = NULL
) {
  part_build("font", rlang::current_env(), ...)
}

#' @rdname tip_base
#' @export
tip_box <- function(
  ...,
  fill = NULL,
  colour = NULL,
  border = NULL,
  radius = NULL,
  padding = NULL,
  bleed = NULL,
  font = NULL,
  color = NULL
) {
  part_build("rect", rlang::current_env(), ...)
}

# ---- Showing them ----------------------------------------------------------------------------------------------------

# A stored value as the R code that gives it again: a colour pair as c(light = "#fff", dark = "#000").
value_code <- function(value, prop) {
  if (part_props[[prop]]$kind != "colour" || identical(names(value), "light")) {
    return(unname(value))
  }
  args <- as.list(value)
  as.call(c(list(as.name("c")), args))
}

# The call that makes a helper's object again.
part_call <- function(part, helper) {
  props <- intersect(helper_props(helper), names(part))
  args <- lapply(props, function(prop) value_code(part[[prop]], prop))
  names(args) <- props
  if (!is.null(part[["font"]])) {
    args$font <- part_call(part[["font"]], "font")
  }
  as.call(c(list(as.name(part_fn[[helper]])), args))
}

# A call as one line.
deparse_call <- function(call) {
  paste(trimws(deparse(call, width.cutoff = 80L)), collapse = " ")
}

# Which helper made a theme part.
part_helper <- function(x) names(part_class)[part_class == class(x)[[1]]]

# A theme part as the call that makes it.
part_format <- function(x) deparse_call(part_call(x, part_helper(x)))

# Prints a theme part.
part_print <- function(x) {
  cli::cat_line(part_format(x))
  invisible(x)
}

#' @export
format.hc_base <- function(x, ...) part_format(x)

#' @export
format.hc_font <- function(x, ...) part_format(x)

#' @export
format.hc_box <- function(x, ...) part_format(x)

#' @export
print.hc_base <- function(x, ...) part_print(x)

#' @export
print.hc_font <- function(x, ...) part_print(x)

#' @export
print.hc_box <- function(x, ...) part_print(x)

# ---- In a theme ------------------------------------------------------------------------------------------------------

# The base and the blocks given to tip_theme(), checked: each is NULL or the helper its block takes.
theme_parts <- function(env, call) {
  base <- theme_part(env$base, "base", "base", call)
  blocks <- lapply(names(theme_blocks()), function(block) {
    theme_part(env[[block]], block, theme_blocks()[[block]]$helper, call)
  })
  names(blocks) <- names(theme_blocks())
  # A helper given nothing sets nothing.
  list(base = if (length(base)) base, blocks = Filter(length, blocks))
}

# A part given to tip_theme() for one place, refused when another helper made it.
theme_part <- function(x, arg, helper, call) {
  if (is.null(x)) {
    return(NULL)
  }
  want <- part_fn[[helper]]
  what <- if (arg == "base") "the whole tip" else paste("the", arg, "block")
  if (!inherits(x, part_class[[helper]])) {
    got <- if (inherits(x, part_class)) paste0("a {.fn ", part_fn[[part_helper(x)]], "}") else "not one"
    # A block named like a role: say where the role goes.
    role <- if (arg %in% names(role_variables)) {
      c(
        i = paste0(
          "For the colour of the words, give {.code base = tip_base(colour = )}, or the {.val ",
          arg,
          "} role in {.arg light}."
        )
      )
    }
    theme_abort(
      c(paste0("{.arg {arg}} styles ", what, " and takes a {.fn ", want, "}; this is ", got, "."), role),
      call = call
    )
  }
  for (prop in intersect(names(x), names(part_props))) {
    only <- part_props[[prop]]$only
    if (!is.null(only) && !arg %in% only) {
      theme_abort(
        c("{.arg {arg}} has {.arg {prop}}, which is for {.arg {only}} only.", i = "Leave it out here."),
        call = call
      )
    }
  }
  x
}

# Every value a theme sets: where it sits in the object (`path`), the form it is written in (`group`: the roles, the
# base, a block, a block's font, or the CSS variables), the variable it writes and how the call names it.
theme_entries <- function(theme) {
  prefix <- engine_names()$prefix
  entry <- function(path, group, variable, label) list(path = path, group = group, variable = variable, label = label)
  out <- list()
  for (mode in c("light", "dark")) {
    for (role in names(theme[[mode]])) {
      variable <- paste0("--", prefix, "-", role_variables[[role]])
      out[[length(out) + 1L]] <- entry(c(mode, role), "roles", variable, sprintf("%s = list(%s = )", mode, role))
    }
  }
  part <- function(x, helper, block, path, label) {
    lapply(intersect(helper_props(helper), names(x)), function(prop) {
      entry(c(path, prop), paste(path, collapse = "/"), part_var(block, prop), sprintf(label, prop))
    })
  }
  if (!is.null(theme$base)) {
    out <- c(out, part(theme$base, "base", NULL, "base", "base = tip_base(%s = )"))
  }
  for (block in names(theme$blocks)) {
    helper <- theme_blocks()[[block]]$helper
    x <- theme$blocks[[block]]
    out <- c(out, part(x, helper, block, c("blocks", block), paste0(block, " = ", part_fn[[helper]], "(%s = )")))
    if (!is.null(x[["font"]])) {
      font <- paste0(block, " = tip_box(font = tip_font(%s = ))")
      out <- c(out, part(x[["font"]], "font", block, c("blocks", block, "font"), font))
    }
  }
  for (name in names(theme$tokens)) {
    out[[length(out) + 1L]] <- entry(c("tokens", name), "tokens", name, name)
  }
  out
}

# Stops when the short form (`light =`, `dark =`) and a helper set the same variable.
theme_check_overlap <- function(theme, call) {
  entries <- theme_entries(theme)
  roles <- Filter(function(e) e$group == "roles", entries)
  parts <- Filter(function(e) e$group != "roles", entries)
  clashes <- unlist(lapply(roles, function(role) {
    hit <- Filter(function(e) e$variable == role$variable, parts)
    if (length(hit)) sprintf("{.code %s} and {.code %s} set the same thing.", role$label, hit[[1]]$label)
  }))
  if (length(clashes)) {
    theme_abort(
      c(clashes, i = "Give each one way: with the helpers, or as a role in {.arg light} and {.arg dark}."),
      call = call
    )
  }
  invisible()
}

# The variables of the base and the blocks in a mode, as a named character vector.
parts_vars <- function(theme, mode) {
  vars <- function(x, helper, block) {
    props <- intersect(helper_props(helper), names(x))
    if (identical(helper, "base")) {
      extra <- names(Filter(function(prop) !length(prop$helpers), part_props))
      props <- c(props, intersect(extra, names(x)))
    }
    values <- lapply(props, function(prop) value_css(x[[prop]], part_props[[prop]]$kind, mode))
    names(values) <- vapply(props, function(prop) part_var(block, prop), "")
    unlist(Filter(Negate(is.null), values))
  }
  out <- if (!is.null(theme$base)) vars(theme$base, "base", NULL)
  for (block in names(theme$blocks)) {
    x <- theme$blocks[[block]]
    out <- c(
      out,
      vars(x, theme_blocks()[[block]]$helper, block),
      if (!is.null(x[["font"]])) vars(x[["font"]], "font", block)
    )
  }
  out %||% character()
}

# ---- Adding themes ---------------------------------------------------------------------------------------------------

# Sets a value deep in a list.
path_set <- function(x, path, value) {
  if (length(path) == 1L) {
    x[[path]] <- value
    return(x)
  }
  x[[path[[1]]]] <- path_set(x[[path[[1]]]] %||% list(), path[-1], value)
  x
}

# Reads a value deep in a list.
path_get <- function(x, path) {
  for (step in path) {
    x <- x[[step]]
  }
  x
}

# The base and the blocks in the table's order, each with its class.
theme_tidy <- function(theme) {
  tidy <- function(x, helper) {
    out <- unclass(x)[intersect(c(helper_props(helper), "font"), names(x))]
    if (length(out[["font"]])) {
      out[["font"]] <- tidy(out[["font"]], "font")
    } else {
      out[["font"]] <- NULL
    }
    if (length(out)) new_tip_part(out, helper)
  }
  # `[<-` with list(NULL) keeps the field when the base is gone.
  theme["base"] <- list(if (!is.null(theme$base)) tidy(theme$base, "base"))
  blocks <- intersect(names(theme_blocks()), names(theme$blocks))
  blocks <- lapply(stats::setNames(blocks, blocks), function(block) {
    tidy(theme$blocks[[block]], theme_blocks()[[block]]$helper)
  })
  theme$blocks <- Filter(Negate(is.null), blocks)
  # A list emptied by `+` keeps an empty names attribute; an empty field is list(), as tip_theme() gives it.
  for (field in c("light", "dark", "tokens")) {
    if (!length(theme[[field]])) {
      theme[[field]] <- list()
    }
  }
  theme
}

# ---- A theme as plain data -------------------------------------------------------------------------------------------

# A theme as one plain nested list, for a file: `mode`, `base`, then one entry per block. A colour is
# list(light = , dark = ). The roles fold into the base and the code block; a role that is not a colour and differs
# between light and dark stays in `light` and `dark`. CSS variables are in `variables`.
theme_data <- function(theme) {
  as_plain <- function(x, helper) {
    out <- lapply(intersect(helper_props(helper), names(x)), function(prop) {
      if (part_props[[prop]]$kind == "colour") as.list(x[[prop]]) else x[[prop]]
    })
    names(out) <- intersect(helper_props(helper), names(x))
    if (!is.null(x[["font"]])) {
      out$font <- as_plain(x[["font"]], "font")
    }
    out
  }
  folded <- theme_fold(theme)
  out <- list(mode = theme$mode)
  if (!is.null(folded$base)) {
    out$base <- as_plain(folded$base, "base")
  }
  for (block in names(folded$blocks)) {
    out[[block]] <- as_plain(folded$blocks[[block]], theme_blocks()[[block]]$helper)
  }
  for (mode in c("light", "dark")) {
    if (length(folded[[mode]])) {
      out[[mode]] <- folded[[mode]]
    }
  }
  if (length(theme$tokens)) {
    out$variables <- theme$tokens
  }
  out
}

# The roles moved to the base and block properties that write the same variables. A colour role becomes a light and
# dark pair; another role moves when dark leaves it out or gives the same value.
theme_fold <- function(theme) {
  slots <- theme_entries(theme_every_part())
  prefix <- engine_names()$prefix
  for (role in union(names(theme$light), names(theme$dark))) {
    variable <- paste0("--", prefix, "-", role_variables[[role]])
    slot <- Filter(function(e) e$variable == variable, slots)
    # A role no helper sets (`pulse`) stays a role.
    if (!length(slot)) {
      next
    }
    path <- slot[[1]]$path
    light <- theme$light[[role]]
    dark <- theme$dark[[role]]
    if (part_props[[path[[length(path)]]]]$kind == "colour") {
      value <- c(light = light, dark = dark)
    } else if (!is.null(light) && (is.null(dark) || identical(dark, light)) && prop_takes(light, path)) {
      value <- light
    } else {
      next
    }
    theme <- path_set(theme, path, value)
    theme$light[[role]] <- NULL
    theme$dark[[role]] <- NULL
  }
  theme_tidy(theme)
}

# Whether a role's value folds into the helper property at `path`. A percentage stays a
# role, so that the data keeps its shape and reads back.
prop_takes <- function(value, path) {
  if (is.character(value) && any(endsWith(value, "%"))) {
    return(FALSE)
  }
  kind <- value_kinds()[[part_props[[path[[length(path)]]]]$kind]]
  !is.null(do.call(kind$read, c(list(value), kind$with)))
}

# A theme with every property of the base and of every block set, so that its entries name every variable.
theme_every_part <- function() {
  every <- function(helper) {
    props <- helper_props(helper)
    stats::setNames(as.list(props), props)
  }
  blocks <- lapply(theme_blocks(), function(block) every(block$helper))
  new_tip_theme(base = every("base"), blocks = blocks)
}

# A part of a theme given as data is a list with a name for each value: anything else would be dropped unread.
check_named_part <- function(x, where, call) {
  given <- names(x)
  if (length(x) && (is.null(given) || !all(nzchar(given)) || anyDuplicated(given))) {
    theme_abort("{.arg {where}} must give each value a name, each name once.", call = call)
  }
  invisible()
}

# A theme from theme_data()'s list, read back from JSON or not, through the same checks as a call.
theme_from_data <- function(x, call = rlang::caller_env()) {
  x <- data_unbox(x)
  part <- function(values, helper, where) {
    check_named_part(values, where, call)
    args <- lapply(names(values), function(prop) {
      value <- values[[prop]]
      if (prop == "font") {
        part(value, "font", "font")
      } else if (identical(part_props[[prop]]$kind, "colour")) {
        unlist(value)
      } else {
        value
      }
    })
    names(args) <- names(values)
    do.call(part_fn[[helper]], args)
  }
  args <- x[setdiff(names(x), "variables")]
  if (!is.null(args[["base"]])) {
    args[["base"]] <- part(args[["base"]], "base", "base")
  }
  for (block in intersect(names(args), names(theme_blocks()))) {
    args[[block]] <- part(args[[block]], theme_blocks()[[block]]$helper, block)
  }
  theme <- do.call("tip_theme", args)
  if (!is.null(x[["variables"]])) {
    theme$tokens <- theme_tokens(x[["variables"]], call)$tokens
  }
  theme
}

# A list read from JSON without `auto_unbox`: each value is a list of one. Those become the value again.
data_unbox <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  if (is.null(names(x)) && length(x) == 1L && is.atomic(x[[1]])) {
    return(x[[1]])
  }
  lapply(x, data_unbox)
}

# The base property that writes the same variable as a role: `fill` for `bg`, `colour` for `text`.
role_prop <- function(role) {
  variable <- paste0("--", engine_names()$prefix, "-", role_variables[[role]])
  props <- helper_props("base")
  props[vapply(props, function(prop) part_var(NULL, prop) == variable, NA)]
}

# The role that writes a block's fill, if one does: `code_bg` for the code block.
fill_role <- function(block) {
  variables <- paste0("--", engine_names()$prefix, "-", role_variables)
  names(role_variables)[variables == part_var(block, "fill")]
}
