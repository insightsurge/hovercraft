# tip_toolbar(): the buttons area of a tip (pin, Close, More) as a part of a style: how far it sits in from the tip's
# edges, whether a chip sits behind it, whether its buttons are round, and their icons. The first three are the
# engine's preset keys buttons_offset, buttons_chip and buttons_shape, which the engine also reads as page and tag
# settings (`--<prefix>-tip-buttons-offset|chip|shape`); R writes them the way it writes `gap`, and the engine decides
# which value wins. The icons are R's own (R/icons.R). Colours of each button stay in tip_theme(buttons = ).

new_tip_toolbar <- function(parts) {
  structure(Filter(Negate(is.null), parts), class = "hovercraft_toolbar")
}

# TRUE, FALSE or NULL.
tip_toolbar_flag <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg(checkmate::check_flag(x), arg, "Give {.code TRUE}, {.code FALSE} or {.code NULL}.", call)
  x
}

# `near` over `far`, part by part; the icons merge button by button. Either may be NULL.
tip_toolbar_over <- function(near, far) {
  if (is.null(near) || is.null(far)) {
    return(near %||% far)
  }
  parts <- c(unclass(far)[setdiff(names(far), names(near))], unclass(near))
  parts$icons <- tip_icons_over(near$icons, far$icons)
  new_tip_toolbar(parts)
}

# The engine's page and tag settings for the parts that are not icons, as the values of their CSS variables, named by
# the engine's own setting names (the preset field's `maps_to`).
tip_toolbar_values <- function(buttons) {
  values <- list()
  name <- function(field) tip_size_field(field)$maps_to
  if (!is.null(buttons$offset)) {
    values[[name("buttons_offset")]] <- paste0(buttons$offset, "px")
  }
  if (!is.null(buttons$chip)) {
    values[[name("buttons_chip")]] <- if (buttons$chip) "1" else "0"
  }
  if (!is.null(buttons$rounded)) {
    values[[name("buttons_shape")]] <- if (buttons$rounded) "round" else "square"
  }
  values
}

#' The buttons area of a tip
#'
#' `r lifecycle::badge("experimental")`
#' Says how the buttons area of a tip looks: the pin button, Close and More when they sit in the corner of the tip. Give
#' it to [tip_style()] as `toolbar =`, or alone as `style =`, which means the same. A part left out is inherited: from
#' the preset, the page, or the hovercraft tip engine's own look. The nearer value wins, one part at a time, and a value
#' set beside a preset beats the value the preset gives.
#'
#' R writes the three settings as the hovercraft tip engine reads them: a whole number of pixels, `1` or `0`, and
#' `square` or `round`. If you write their CSS variables yourself, note that the engine is stricter here than for `gap`:
#' a decimal, a unit other than `px`, a `calc()` or a capital letter is ignored, with one note in the browser's console.
#' A setting beats a preset on the same element, and a preset on an element nearer the tip beats a setting farther out.
#'
#' The colours, border and corner of each button stay in [tip_theme()] (`buttons = `); the names of the buttons (Copy,
#' Close, Pin and More, and the others) stay in `labels` (see [use_hovercraft()]); where More sits on one item stays in
#' [tip_more()] (`where =`).
#'
#' @section Icons:
#' `r lifecycle::badge("experimental")`
#' `icons` changes the icons of a tip's own buttons: a named list of icon tags, such as `bsicons::bs_icon()` or
#' `fontawesome::fa()`, as `tip_marker(icon = )` takes. The names are `pin` (the pin button), `close` (Close, an x with
#' no icon given) and `more` (More with `tip_more(where = "top")`, and the "More when pinned" cue of a long form that
#' opens with the pin). A button's name for a screen reader stays its word
#' in `labels` (see [use_hovercraft()]) or in `tip_more(label = )`, and the icon is hidden from it. An icon is drawn as
#' given: never build one from a reader's input. The nearer icon wins one name at a time: a tag
#' that gives only `pin` keeps the page's `close` and `more`.
#'
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param offset How far the buttons area sits in from the tip's top and end edges, in pixels: a whole number from -16
#'   to 8, or `NULL` (the default) to inherit. Below 0 the buttons sit over the edge of the tip, and a tip that floats
#'   keeps that much more room from the window's top and end edges.
#' @param chip `TRUE` for a small fill, edge and shadow behind the buttons, in the tip's own colours, so buttons over
#'   the edge read against the page; `FALSE` for none; or `NULL` (the default) to inherit. The contrast check of a theme
#'   given with it measures the buttons on the chip when there is one.
#' @param rounded `TRUE` for round buttons, `FALSE` for square ones, or `NULL` (the default) to inherit. Round buttons
#'   replace the corner a preset gives its buttons block; square buttons leave it as it is (sober and dense keep their
#'   small corner). A corner you give with `tip_theme(buttons = tip_rect(radius = ))` beats `rounded`.
#' @param icons The icons of the tip's buttons, a named list of icon tags keyed `pin`, `close` and `more`, or `NULL`
#'   (the default) to inherit. See the section on icons.
#'
#' @returns A `hovercraft_toolbar` object, to give to [tip_style()] as `toolbar =`, or as `style =`.
#' @family tooltips
#' @examples
#' tip_style("modern", toolbar = tip_toolbar(offset = -12, chip = TRUE, rounded = TRUE))
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the check",
#'   style = tip_toolbar(icons = list(pin = htmltools::tags$span("*")))
#' )
#' @export
tip_toolbar <- function(..., offset = NULL, chip = NULL, rounded = NULL, icons = NULL) {
  call <- rlang::current_env()
  tip_check_dots(..., args = c("offset", "chip", "rounded", "icons"), class = "hovercraft_error_style")
  new_tip_toolbar(list(
    offset = tip_style_number(offset, "offset", call, field = "buttons_offset"),
    chip = tip_toolbar_flag(chip, "chip", call),
    rounded = tip_toolbar_flag(rounded, "rounded", call),
    icons = tip_check_icons(icons, "icons", call)
  ))
}

#' @export
format.hovercraft_toolbar <- function(x, ...) {
  parts <- c(
    if (!is.null(x$offset)) paste0("offset = ", x$offset),
    if (!is.null(x$chip)) paste0("chip = ", x$chip),
    if (!is.null(x$rounded)) paste0("rounded = ", x$rounded),
    if (!is.null(x$icons)) paste0("icons = list(", tip_icons_shown(x$icons$html), ")")
  )
  paste0("tip_toolbar(", paste(parts, collapse = ", "), ")")
}

#' @export
print.hovercraft_toolbar <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
