# tip_join(): how a tip joins its item, with the join's size, where along the item it lands, and its colour. The type is
# the engine's join attribute (what `tip_style(join = "curve")` already writes); the size and the anchor are its preset
# keys join_size and join_anchor (page and tag settings `--<prefix>-tip-join-size|anchor`), and the colour is the base
# theme role join-colour (`--<prefix>-tip-join-colour`). R writes them the way it writes `gap` and theme colours, and
# the engine decides which value wins. The types, ranges, anchors and contrast target are read from the engine's page
# contract (tip.json), never typed here.

tip_join_types <- function() unlist(tip_contract()$join$values)

tip_join_anchors <- function() unlist(tip_size_field("join_anchor")$values)

# The contract's rule for the size of one join type: its range, whether it is a whole number, and its default.
tip_join_size_rule <- function(type) tip_size_field("join_size")$by_join[[type]]

# The contract's contrast target for join_colour on the tip's fill (3:1).
tip_join_contrast_target <- function() {
  pairs <- tip_contract()$presets_fields$contrast$pairs
  hit <- Filter(function(p) identical(p$pair, "join_colour/bg"), pairs)
  hit[[1]]$needs
}

new_tip_join <- function(type = NULL, size = NULL, anchor = NULL, colour = NULL) {
  out <- Filter(Negate(is.null), list(type = type, size = size, anchor = anchor, colour = colour))
  if (!length(out)) {
    out <- list()
  }
  structure(out, class = "hc_join")
}

# `size =`: NULL, or one number in the contract's range for `type` (or any join type when `type` is NULL). An arrow
# takes a whole number, the lines decimals; a join of none has no size, so a size with it warns and is dropped, as the
# engine would ignore it.
tip_join_size <- function(x, type, arg, call) {
  rule <- tip_contract()$settings$join_size
  if (!is.null(x) && is.null(type)) {
    return(tip_join_size_any(rule, x, arg, call))
  }
  # The settings row says what the size depends on; the preset field holds only the widest range. The classes are the
  # documented ones (see `tip_join()`): the engine's word for what the size depends on never forms them.
  tip_check_value(
    rule,
    x,
    arg,
    call,
    what = "a join",
    class = "hc_error_style_join_size",
    on = type,
    warning_class = "hc_warning_join_size"
  )
}

# When `type` is left out, check that `size` fits at least one join type's range in the contract.
tip_join_size_any <- function(rule, x, arg, call) {
  tip_arg(
    checkmate::check_number(x, finite = TRUE),
    arg,
    "Give one number (px), or {.code NULL} for the default size of a join.",
    call
  )
  ranges <- rule[[paste0("by_", rule$depends_on)]]
  fits <- vapply(
    ranges,
    function(part) x >= part$min && x <= part$max && (!isTRUE(part$whole) || x == round(x)),
    NA
  )
  if (!any(fits)) {
    say <- sub("^a number or Npx: ", "", tip_size_field("join_size")$say)
    tip_style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which no join can take.",
        i = paste0("Give ", tip_escape(say), " (px).")
      ),
      class = c("hc_error_style_range", "hc_error_style_join_size"),
      call = call
    )
  }
  if (all(vapply(ranges[fits], function(part) isTRUE(part$whole), NA))) as.integer(x) else x
}

# `anchor =`: NULL, or one of the contract's anchors.
tip_join_anchor <- function(x, arg, call) {
  tip_check_value(
    tip_size_field("join_anchor"),
    x,
    arg,
    call,
    what = "an anchor",
    class = "hc_error_style_join_anchor"
  )
}

# `colour =`: NULL, one colour for both modes, or a light and dark pair, read with tip_read_colour().
tip_join_colour <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  got <- tip_read_colour(x)
  if (is.null(got)) {
    tip_style_abort(
      c(
        "{.arg {arg}} is not valid: {.code {paste(deparse(x), collapse = ' ')}}.",
        i = paste0("It takes ", tip_kinds()$colour$takes, ".")
      ),
      class = "hc_error_style_join_colour",
      call = call
    )
  }
  got
}

# Warns when a join's colour is below the contract's contrast target (3:1) on the tip's fill, in each mode it uses.
tip_join_contrast <- function(colour, call, type = NULL, theme = NULL, assumed = tip_assumed) {
  if (is.null(colour) || identical(type, "none")) {
    return(invisible())
  }
  option <- getOption("hovercraft.contrast_warnings", TRUE)
  if (!isTRUE(option) && !isFALSE(option)) {
    tip_warn(
      "{.code options(hovercraft.contrast_warnings)} must be {.code TRUE} or {.code FALSE}; using {.code TRUE}.",
      class = "hc_warning_option",
      .frequency = "once",
      .frequency_id = "hc-contrast-option"
    )
  } else if (isFALSE(option)) {
    return(invisible())
  }
  target <- tip_join_contrast_target()
  modes <- if (!is.null(theme) && !identical(theme$mode, "auto")) theme$mode else c("light", "dark")
  found <- list()
  for (mode in modes) {
    ink <- tip_mode_colour(colour, mode)
    if (is.null(ink) || tip_is_var(ink)) {
      next
    }
    roles <- if (!is.null(theme)) tip_contrast_role_values(theme, mode) else list()
    fill <- tip_fill_over(roles$bg %||% assumed[[mode]][["bg"]], tip_page[[mode]])
    if (is.null(fill)) {
      next
    }
    said <- sprintf(
      "In %%s mode the join's {.field colour} {.code %s} on the tip's fill {.code %s} has contrast %%s:1.",
      ink,
      fill
    )
    hint <- sprintf(
      "A join needs %s:1. The colours are kept; change the join colour or the fill.",
      target
    )
    found <- tip_pair_add(found, paste(ink, fill), ink, fill, mode, said, hint)
  }
  for (pair in found) {
    ratio <- tip_contrast(pair$ink, pair$fill)
    if (ratio < target) {
      said <- sprintf(pair$said, paste(pair$modes, collapse = " and "), format(round(ratio, 2), nsmall = 2))
      tip_warn(c(said, i = pair$hint), class = "hc_warning_contrast", call = call)
    }
  }
  invisible()
}

# `near` over `far`, part by part, for the size and the anchor of a style (its `join` word is merged by the caller). A
# size set farther out is kept only when the nearer join can take it: a 10 for an arrow means nothing to a curve.
tip_join_size_over <- function(near_size, far_size, type) {
  if (is.null(near_size) && is.null(far_size) || is.null(type)) {
    return(near_size %||% far_size)
  }
  rule <- tip_join_size_rule(type)
  if (!is.null(near_size)) {
    # A size given with no type of its own meets the type it merges with here: drop one that type cannot take.
    if (!is.null(rule) && !tip_join_size_fits(rule, near_size)) {
      tip_warn(
        c(
          "A join {.arg size} of {near_size} does not fit a {.val {type}} join, so it is left out.",
          i = "Give {.arg type} with {.arg size} in {.fn tip_join}."
        ),
        class = "hc_warning_style_join",
        .frequency = "once",
        .frequency_id = "hc-join-size-type"
      )
      return(NULL)
    }
    return(near_size)
  }
  if (!is.null(rule) && tip_join_size_fits(rule, far_size)) far_size else NULL
}

tip_join_size_fits <- function(rule, size) {
  size >= rule$min && size <= rule$max && (!isTRUE(rule$whole) || size == round(size))
}

# The engine's page and tag settings for a style's join size and anchor, as the values of their CSS variables, named by
# the engine's own setting names (the preset field's `maps_to`).
tip_join_values <- function(style) {
  values <- list()
  if (!is.null(style$join_size)) {
    values[[tip_size_field("join_size")$maps_to]] <- paste0(style$join_size, "px")
  }
  if (!is.null(style$join_anchor)) {
    values[[tip_size_field("join_anchor")$maps_to]] <- style$join_anchor
  }
  values
}

#' How a tip joins its item
#'
#' `r lifecycle::badge("experimental")`
#' Says how a tip joins its item: the kind of join, its size, where along the item's edge it lands, and its colour.
#' Give it to [tip_style()] as `join =`, or alone as `style =`, which means the same. A word, as in
#' `tip_style(join = "curve")`, is the same as `tip_join("curve")`.
#'
#' The kinds are those of the hovercraft tip engine: `"arrow"` (a small square turned on its corner), `"line"` (a
#' straight stroke), `"leader"` (an elbow with a dot on the item), `"curve"` (a soft S) and `"none"` (no join).
#' Leave `type` out (`NULL`, the default) to keep whatever the preset, page or tag already gives, as in
#' `tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))`.
#'
#' `size` is the side of an arrow's square, a whole number of pixels from 8 to 12 (8 when left out), or the stroke of a
#' line, leader or curve, from 1 to 4 pixels with decimals (1.25 when left out; a leader's dot grows with it). R checks
#' it against the ranges in the engine's page contract, so a size a join cannot take stops with an error that names
#' the range. A join of `"none"` has no size: a `size` given with it warns (class `hc_warning_join_size`) and is
#' not written.
#'
#' `anchor` says where along the item's facing edge the join lands: `"center"` (the engine's default), `"start"` or
#' `"end"` (a short way in from that end of the edge; the right edge is the start in a right-to-left page), or `"auto"`,
#' which is where the pointer entered the item and stays there once the tip is pinned. A key press, a tap and a
#' disabled item have no point of entry, so they join at the centre. A table row's tip opens at the pointer and draws
#' no join; the tips of cells and headers draw one.
#'
#' `colour` sets the colour of the join (the line, leader, curve, leader dot, or arrow edge) in light and dark mode.
#' Give one colour for both modes, or a pair such as `c(light = "#1D4ED8", dark = "#93C5FD")`. A colour is read the
#' same way as theme colours (a colour name, hex, `rgb()`, `rgba()`, three numbers from 0 to 255, or a CSS variable).
#' Like `accent` in [tip_theme()], a join colour is checked for contrast against the tip's fill in light and dark mode
#' (3:1 target from the engine's contract); a lower ratio warns with class `hc_warning_contrast` and keeps the colours.
#' Set `options(hovercraft.contrast_warnings = FALSE)` to silence contrast warnings.
#'
#' A `tip_join()` sets only what it is given. What it leaves out is inherited, the nearest value winning:
#' `tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))` on a preset keeps the join type, size and anchor of the
#' preset, and `tip_join("line", size = 2)` on a tag keeps the page's anchor and colour. A size set farther out is kept
#' only when the nearer join can take it. A preset given in [use_hovercraft()] replaces the join that
#' `options(hovercraft.style = )` gives, as it replaces the option's pulse.
#'
#' @param type How the tip joins its item: `"arrow"`, `"line"`, `"leader"`, `"curve"` or `"none"`, or `NULL` (the
#'   default) to keep whatever the preset, page or tag gives.
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param size The size of the join in pixels, or `NULL` (the default) for the usual size of a join: a whole number
#'   from 8 to 12 for an arrow, from 1 to 4 (decimals allowed) for a line, leader or curve. A size with `"none"` warns.
#' @param anchor Where along the item the join lands: `"center"`, `"start"`, `"end"` or `"auto"`, or `NULL` (the
#'   default) to inherit, which is the centre when nothing sets it.
#' @param colour The colour of the join: one colour for both modes, a light and dark pair such as
#'   `c(light = "#1D4ED8", dark = "#93C5FD")`, a CSS variable, or `NULL` (the default) to inherit the tip's edge colour.
#'
#' @returns A `hc_join` object, to give to [tip_style()] as `join =`, or as `style =`.
#' @family tooltips
#' @examples
#' tip_style(join = tip_join("curve", size = 2.5))
#' tip_style("modern", join = tip_join("arrow", size = 12, anchor = "start"))
#' tip_style("swiss", join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD")))
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the check",
#'   style = tip_join("leader", anchor = "auto")
#' )
#' @export
tip_join <- function(type = NULL, ..., size = NULL, anchor = NULL, colour = NULL) {
  call <- rlang::current_env()
  tip_check_dots(..., args = c("type", "size", "anchor", "colour"), class = "hc_error_style")
  if (!is.null(type)) {
    tip_arg_string(type, "type", call = call)
    type <- tip_style_join(type, "type", call)
  }
  colour <- tip_join_colour(colour, "colour", call)
  tip_join_contrast(colour, call, type = type)
  new_tip_join(type, tip_join_size(size, type, "size", call), tip_join_anchor(anchor, "anchor", call), colour)
}

#' @export
format.hc_join <- function(x, ...) {
  parts <- c(
    if (!is.null(x$type)) encodeString(x$type, quote = "\""),
    if (!is.null(x$size)) paste0("size = ", x$size),
    if (!is.null(x$anchor)) paste0("anchor = ", encodeString(x$anchor, quote = "\"")),
    if (!is.null(x$colour)) paste0("colour = ", tip_deparse(tip_value_code(x$colour, "join_colour")))
  )
  paste0("tip_join(", paste(parts, collapse = ", "), ")")
}

#' @export
print.hc_join <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
