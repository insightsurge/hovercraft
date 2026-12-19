# tip_join(): how a tip joins its item, with the join's size and where along the item it lands. The type is the engine's
# join attribute (what `tip_style(join = "curve")` already writes); the size and the anchor are its preset keys
# join_size and join_anchor, which the engine also reads as page and tag settings (`--<prefix>-tip-join-size|anchor`).
# R writes them the way it writes `gap` and the toolbar's values, and the engine decides which value wins. The types,
# the ranges and the anchors are read from the engine's page contract (tip.json), never typed here.

tip_join_types <- function() unlist(tip_contract()$join$values)

tip_join_anchors <- function() unlist(tip_size_field("join_anchor")$values)

# The contract's rule for the size of one join type: its range, whether it is a whole number, and its default.
tip_join_size_rule <- function(type) tip_size_field("join_size")$by_join[[type]]

new_tip_join <- function(type, size = NULL, anchor = NULL) {
  structure(Filter(Negate(is.null), list(type = type, size = size, anchor = anchor)), class = "hovercraft_join")
}

# `size =`: NULL, or one number in the contract's range for `type`. An arrow takes a whole number, the lines decimals; a
# join of none has no size, so a size with it warns and is dropped, as the engine would ignore it.
tip_join_size <- function(x, type, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg(
    checkmate::check_number(x, finite = TRUE),
    arg,
    "Give one number (px), or {.code NULL} for the default size of the join.",
    call
  )
  rule <- tip_join_size_rule(type)
  if (is.null(rule)) {
    sized <- names(tip_size_field("join_size")$by_join)
    tip_warn(
      c(
        "{.arg {arg}} is ignored: a join of {.val {type}} has no size.",
        i = paste0("Give a size with a join of ", paste0("{.val ", sized, "}", collapse = ", "), ".")
      ),
      class = "hovercraft_warning_join_size",
      call = call
    )
    return(NULL)
  }
  whole <- isTRUE(rule$whole)
  if (x < rule$min || x > rule$max || (whole && x != round(x))) {
    tip_style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which a join of {.val {type}} cannot take.",
        i = paste0(
          "A size for {.val {type}} is ",
          if (whole) "a whole number" else "a number (decimals allowed)",
          " from {rule$min} to {rule$max} (px)."
        )
      ),
      class = c("hovercraft_error_style_range", "hovercraft_error_style_join_size"),
      call = call
    )
  }
  if (whole) as.integer(x) else x
}

# `anchor =`: NULL, or one of the contract's anchors.
tip_join_anchor <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg_string(x, arg, call = call)
  known <- tip_join_anchors()
  if (!x %in% known) {
    tip_style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which is not an anchor.",
        i = paste0("The choices are ", paste0("{.val ", known, "}", collapse = ", "), ".", tip_near(x, known))
      ),
      class = "hovercraft_error_style_join_anchor",
      call = call
    )
  }
  x
}

# `near` over `far`, part by part, for the size and the anchor of a style (its `join` word is merged by the caller). A
# size set farther out is kept only when the nearer join can take it: a 10 for an arrow means nothing to a curve.
tip_join_size_over <- function(near_size, far_size, type) {
  if (!is.null(near_size) || is.null(far_size) || is.null(type)) {
    return(near_size %||% far_size)
  }
  rule <- tip_join_size_rule(type)
  fits <- !is.null(rule) &&
    far_size >= rule$min &&
    far_size <= rule$max &&
    (!isTRUE(rule$whole) || far_size == round(far_size))
  if (fits) far_size else NULL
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
#' Says how a tip joins its item: the kind of join, its size, and where along the item's edge it lands. Give it to
#' [tip_style()] as `join =`, or alone as `style =`, which means the same. A word, as in `tip_style(join = "curve")`, is
#' the same as `tip_join("curve")`.
#'
#' The kinds are those of the hovercraft tip engine: `"arrow"` (the default, a small square turned on its corner),
#' `"line"` (a straight stroke), `"leader"` (an elbow with a dot on the item), `"curve"` (a soft S) and `"none"` (a gap
#' and no join). Only the tip's own colours draw them; the colour of a line stays in [tip_theme()].
#'
#' `size` is the side of an arrow's square, a whole number of pixels from 8 to 12 (8 when left out), or the stroke of a
#' line, leader or curve, from 1 to 4 pixels with decimals (1.25 when left out; a leader's dot grows with it). R checks
#' it against the ranges in the engine's page contract, so a size an arrow cannot take stops with an error that names
#' the range. A join of `"none"` has no size: a `size` given with it warns (class `hovercraft_warning_join_size`) and is
#' not written.
#'
#' `anchor` says where along the item's facing edge the join lands: `"center"` (the engine's default), `"start"` or
#' `"end"` (a short way in from that end of the edge; the right edge is the start in a right-to-left page), or `"auto"`,
#' which is where the pointer entered the item and stays there once the tip is pinned. A key press, a tap and a
#' disabled item have no point of entry, so they join at the centre. A table row's tip opens at the pointer and draws
#' no join; the tips of cells and headers draw one.
#'
#' A `tip_join()` always sets its type, and sets its size and its anchor only when they are given; a plain word sets
#' only the type. What it does not set is inherited, the nearest value winning: `tip_join("line", size = 2)` on a tag
#' keeps the page's anchor, and with nothing set anywhere the join lands at the centre. A size set farther out is kept
#' only when the nearer join can take it. A preset given in [use_hovercraft()] replaces the join that
#' `options(hovercraft.style = )` gives, as it replaces the option's pulse.
#'
#' @param type How the tip joins its item: `"arrow"` (the default), `"line"`, `"leader"`, `"curve"` or `"none"`.
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param size The size of the join in pixels, or `NULL` (the default) for the usual size of a join: a whole number
#'   from 8 to 12 for an arrow, from 1 to 4 (decimals allowed) for a line, leader or curve. A size with `"none"` warns.
#' @param anchor Where along the item the join lands: `"center"`, `"start"`, `"end"` or `"auto"`, or `NULL` (the
#'   default) to inherit, which is the centre when nothing sets it.
#'
#' @returns A `hovercraft_join` object, to give to [tip_style()] as `join =`, or as `style =`.
#' @family tooltips
#' @examples
#' tip_style(join = tip_join("curve", size = 2.5))
#' tip_style("modern", join = tip_join("arrow", size = 12, anchor = "start"))
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the check",
#'   style = tip_join("leader", anchor = "auto")
#' )
#' @export
tip_join <- function(type = "arrow", ..., size = NULL, anchor = NULL) {
  call <- rlang::current_env()
  tip_check_dots(..., args = c("type", "size", "anchor"), class = "hovercraft_error_style")
  tip_arg_string(type, "type", call = call)
  type <- tip_style_join(type, "type", call)
  new_tip_join(type, tip_join_size(size, type, "size", call), tip_join_anchor(anchor, "anchor", call))
}

#' @export
format.hovercraft_join <- function(x, ...) {
  parts <- c(
    encodeString(x$type, quote = "\""),
    if (!is.null(x$size)) paste0("size = ", x$size),
    if (!is.null(x$anchor)) paste0("anchor = ", encodeString(x$anchor, quote = "\""))
  )
  paste0("tip_join(", paste(parts, collapse = ", "), ")")
}

#' @export
print.hovercraft_join <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
