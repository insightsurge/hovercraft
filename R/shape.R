# tip_shape(): the shape of the tip box, its strength (intensity from -1 to 1) and its own colour. The type is the
# engine's preset key `shape`, which the engine also reads as a page and tag setting (`--<prefix>-tip-shape`); R renames
# the engine's `block` to `offset` in one place here. Intensity maps piecewise straight onto the engine's `shape_size`
# range (`by_shape`), never typed in R; colour sets the engine's base theme role `shape-colour` without a contrast
# check.

# The R word for each engine shape word that R renames.
shape_aliases <- c(offset = "block")

# A shape's name in the engine, from the word R takes.
shape_engine_name <- function(word) {
  if (word %in% names(shape_aliases)) shape_aliases[[word]] else word
}

# A shape's word in R, from the engine's name.
shape_r_name <- function(word) {
  hit <- names(shape_aliases)[shape_aliases == word]
  if (length(hit)) hit[[1]] else word
}

# The shapes R takes.
shape_names <- function() {
  vapply(unlist(size_field("shape")$values), shape_r_name, "", USE.NAMES = FALSE)
}

# The shapes that have a size.
shape_sized_names <- function() {
  vapply(names(size_field("shape_size")$by_shape), shape_r_name, "", USE.NAMES = FALSE)
}

# Maps a shape's intensity (-1 to +1) onto its pixel size from the engine's page contract, piecewise straight:
# -1 to 0 runs min to default, 0 to +1 runs default to max. Returns NULL for a shape with no size range (`card`).
shape_size_px <- function(shape, intensity) {
  engine <- shape_engine_name(shape)
  rule <- size_field("shape_size")$by_shape[[engine]]
  if (is.null(rule)) {
    return(NULL)
  }
  if (intensity <= 0) {
    rule$default + intensity * (rule$default - rule$min)
  } else {
    rule$default + intensity * (rule$max - rule$default)
  }
}

# The inverse of shape_size_px(): the intensity (-1 to +1) that gives `px`, the shape size a preset file sets. NULL
# `px` is a preset that sets no size, so the shape keeps the engine's default size (intensity 0); a size outside the
# shape's range is one the engine ignores in favour of that default, so it is 0 too. `card` has no size range: NA.
shape_intensity <- function(shape, px = NULL) {
  rule <- size_field("shape_size")$by_shape[[shape_engine_name(shape)]]
  if (is.null(rule)) {
    return(NA_real_)
  }
  if (is.null(px) || px < rule$min || px > rule$max) {
    return(0)
  }
  if (px <= rule$default) {
    (px - rule$default) / (rule$default - rule$min)
  } else {
    (px - rule$default) / (rule$max - rule$default)
  }
}

# The shape a preset's file draws, as R's word: its own, else the engine's default shape. Keys are read by exact name:
# `$` on a list takes a partial match, so a file with `shape_size` and no `shape` would read the size as the shape.
preset_shape <- function(file) {
  shape_r_name(file[["shape"]] %||% size_field("shape")$default)
}

# The intensity that gives the shape size a preset's file sets (`shape_size`, a key of the file's top level).
preset_intensity <- function(file) {
  shape_intensity(preset_shape(file), file[["shape_size"]])
}

# The shape a style draws for mapping `intensity`: its own shape, else its preset's shape (defaulting to the engine's
# default shape when the preset names none), else NULL when neither is known here.
shape_effective <- function(style) {
  if (!is.null(style$shape)) {
    return(style$shape)
  }
  preset <- style$preset
  if (!is.null(preset) && !identical(preset, preset_none())) {
    return(preset_shape(preset_file(preset)))
  }
  NULL
}

# The object `tip_shape()` returns: only what was given.
new_tip_shape <- function(type = NULL, intensity = NULL, colour = NULL) {
  parts <- Filter(Negate(is.null), list(type = type, intensity = intensity, colour = colour))
  if (!length(parts)) {
    parts <- list()
  }
  structure(parts, class = "hc_shape")
}

# `shape =`: NULL, or one of R's shape words.
style_shape <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  arg_string(x, arg, call = call)
  known <- shape_names()
  if (!x %in% known) {
    style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which is not a shape.",
        i = paste0("The choices are ", paste0("{.val ", known, "}", collapse = ", "), ".", did_you_mean(x, known))
      ),
      class = "hc_error_style_shape",
      call = call
    )
  }
  x
}

# `intensity =`: NULL, or one finite number in [-1, 1] for a shape that has a size range.
shape_check_intensity <- function(type, intensity, arg, call) {
  if (is.null(intensity)) {
    return(NULL)
  }
  check_argument(
    checkmate::check_number(intensity, finite = TRUE),
    arg,
    "Give one number from -1 to 1, or {.code NULL} to keep the shape's current size.",
    call
  )
  if (intensity < -1 || intensity > 1) {
    style_abort(
      c(
        "{.arg {arg}} is {.val {intensity}}, which is outside -1 to 1.",
        i = "Give a number from -1 (subtlest) through 0 (the engine's usual size) to 1 (boldest)."
      ),
      class = "hc_error_style_shape",
      call = call
    )
  }
  if (!is.null(type) && is.null(shape_size_px(type, 0))) {
    style_abort(
      c(
        "Shape {.val {type}} has no {.arg {arg}}.",
        i = paste0(
          "Leave {.arg {arg}} out ({.code NULL}), or choose one of ",
          paste0("{.val ", shape_sized_names(), "}", collapse = ", "),
          "."
        )
      ),
      class = "hc_error_style_shape",
      call = call
    )
  }
  as.numeric(intensity)
}

# `colour =`: NULL, one colour for both modes, or a light and dark pair.
shape_colour <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  got <- read_colour(x)
  if (is.null(got)) {
    hc_abort(
      c(
        "{.arg {arg}} is not a colour: {.code {paste(deparse(x), collapse = ' ')}}.",
        i = paste0("It takes ", value_kinds()$colour$takes, ".")
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  got
}

# `shape =`: a word, or a tip_shape(), as a tip_shape().
style_shape_part <- function(x, arg, call) {
  if (inherits(x, "hc_shape") || is.null(x)) {
    return(x)
  }
  new_tip_shape(type = style_shape(x, arg, call))
}

# `near` over `far` for intensity: a nearer intensity wins; a nearer shape with no size range drops a farther intensity.
shape_intensity_over <- function(near, far) {
  if (!is.null(near$shape_intensity)) {
    return(near$shape_intensity)
  }
  if (!is.null(near$shape) && is.null(shape_size_px(near$shape, 0))) {
    return(NULL)
  }
  far$shape_intensity
}

# The engine's page and tag settings for a style's shape and its size, named by the engine's own setting names.
shape_values <- function(style, call = NULL) {
  values <- list()
  if (!is.null(style$shape)) {
    values[[size_field("shape")$maps_to]] <- shape_engine_name(style$shape)
  }
  if (!is.null(style$shape_intensity)) {
    effective <- shape_effective(style)
    if (is.null(effective)) {
      hc_warn(
        c(
          "A shape {.arg intensity} has no shape to apply to here, so it is left out.",
          i = "Give {.arg type} in {.fn tip_shape}, or a preset in the same {.fn tip_style}."
        ),
        class = "hc_warning_style_shape",
        call = call,
        .frequency = "once",
        .frequency_id = "hc-shape-intensity-no-shape"
      )
    }
    px <- if (!is.null(effective)) shape_size_px(effective, style$shape_intensity)
    if (!is.null(px)) {
      values[[size_field("shape_size")$maps_to]] <- paste0(number_css(px), "px")
    }
  }
  values
}

#' The shape of the tip box
#'
#' `r lifecycle::badge("experimental")`
#' Sets how the tip box itself is drawn: the kind of shape, its strength, and the shape's own colour. Give it to
#' [tip_style()] as `shape =`, or alone as `style =`, which means the same. A plain word, as in
#' `tip_style(shape = "cut")`, means the same as `tip_style(shape = tip_shape("cut"))`.
#'
#' The shapes are `"card"` (a rounded box), `"cut"` (the corner nearest the item cut at 45 degrees; a larger rounded
#' corner in a browser that cannot cut one), `"pill"` (fully rounded ends), `"offset"` (a thick edge and a hard offset
#' shadow) and `"edge"` (a bar on the start edge with a small triangle facing the item). On a phone, where a pinned tip
#' is a sheet at the bottom, and in a tip drawn in place, the box stays a card.
#'
#' `intensity` is one number from `-1` to `1`: `-1` is the subtlest the shape goes, `0` is the engine's usual size for
#' that shape, and `1` is the boldest. Each shape has its own range, read from the hovercraft tip engine's page
#' contract. Leaving `intensity` out keeps the size set by the preset or page; giving `0` sets the engine's usual size,
#' overriding a preset that sets its own. `"card"` has no intensity and stops with an error if given one.
#'
#' `colour` sets the shape's own colour (such as the shadow of `"offset"` or the bar and triangle of `"edge"`): one
#' colour for both modes, or a light and dark pair such as `c(light = "#1D4ED8", dark = "#93C5FD")`. It is not checked
#' for contrast.
#'
#' Any argument may be left out to keep what the preset, page or tag gives, including `type`:
#' `tip_shape(intensity = 0.5)` keeps the shape of the preset and changes only its strength. An intensity needs a shape
#' to apply to, so on a tag or page with no preset in the same `tip_style()`, give `type` too; without one the
#' intensity is left out, with a warning.
#'
#' @param type How the tip box is drawn: `"card"`, `"cut"`, `"pill"`, `"offset"` or `"edge"`, or `NULL` (the default)
#'   to keep the shape of the preset or page.
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param intensity Strength of the shape from `-1` (subtlest) through `0` (the engine's usual size) to `1` (boldest),
#'   or `NULL` (the default) to keep the current size. Each shape has its own range. `"card"` has no intensity.
#' @param colour,color The shape's own colour: one colour for both modes, a light and dark pair such as
#'   `c(light = "#1D4ED8", dark = "#93C5FD")`, or `NULL` (the default) to keep the colour of the preset or theme. Not
#'   contrast checked. `color` is the same argument as `colour`: give one of the two.
#'
#' @returns A `hc_shape` object, to give to [tip_style()] as `shape =`, or as `style =`.
#' @family tooltips
#' @examples
#' tip_style(shape = tip_shape("cut", intensity = 0.5))
#' tip_style("swiss", shape = tip_shape("offset", colour = c(light = "#1D4ED8", dark = "#93C5FD")))
#' tip_style("swiss", shape = tip_shape(intensity = 1))
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the check",
#'   style = tip_shape("edge", intensity = -0.5, colour = "#B45309")
#' )
#' @export
tip_shape <- function(type = NULL, ..., intensity = NULL, colour = NULL, color = NULL) {
  call <- rlang::current_env()
  check_dots(..., class = "hc_error_style")
  type <- style_shape(type, "type", call)
  intensity <- shape_check_intensity(type, intensity, "intensity", call)
  colour <- shape_colour(colour_alias(colour, color, call, style_abort), "colour", call)
  new_tip_shape(type = type, intensity = intensity, colour = colour)
}

#' @export
format.hc_shape <- function(x, ...) {
  parts <- c(
    if (!is.null(x$type)) encodeString(x$type, quote = "\""),
    if (!is.null(x$intensity)) paste0("intensity = ", x$intensity),
    if (!is.null(x$colour)) {
      paste0("colour = ", deparse_call(value_code(x$colour, "shape_colour")))
    }
  )
  paste0("tip_shape(", paste(parts, collapse = ", "), ")")
}

#' @export
print.hc_shape <- print_format
