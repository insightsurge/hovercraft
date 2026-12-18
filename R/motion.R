# tip_motion(): how a tip moves, as a part of a style. The words and the delay's range come from the engine's page
# contract, tip.json; its `move` key is `across` in R.

tip_motion_attribute <- function() paste0("data-", tip_names()$prefix, "-motion")

# The parts of a motion, by their R names, and the engine's key where it differs.
tip_motion_parts <- c(enter = "enter", exit = "exit", speed = "speed", across = "move")

tip_motion_words <- function(part) unlist(tip_size_field("motion")$keys[[tip_motion_parts[[part]]]]$values)

# The entrances that --<prefix>-tip-motion, the engine's CSS variable, can carry.
tip_motion_css_words <- function() unlist(tip_size_field("motion")$values)

tip_motion_word <- function(x, part, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg_string(x, arg, call = call)
  known <- tip_motion_words(part)
  what <- if (identical(part, "enter")) "a motion" else "a choice for it"
  if (!x %in% known) {
    tip_style_abort(
      c(
        sprintf("{.arg {arg}} is {.val {x}}, which is not %s.", what),
        i = paste0("The choices are ", paste0("{.val ", known, "}", collapse = ", "), ".", tip_near(x, known))
      ),
      class = "hovercraft_error_style_motion",
      call = call
    )
  }
  x
}

new_tip_motion <- function(parts) {
  structure(Filter(Negate(is.null), parts), class = "hovercraft_motion")
}

# `near` over `far`, part by part. Either may be NULL.
tip_motion_over <- function(near, far) {
  if (is.null(near) || is.null(far)) {
    return(near %||% far)
  }
  parts <- c(unclass(far)[setdiff(names(far), names(near))], unclass(near))
  new_tip_motion(parts[intersect(c(names(tip_motion_parts), "delay"), names(parts))])
}

# What the engine's motion setting takes from the attribute, by its own keys, or NULL where the CSS variable says it
# all: a `fade`, `slide` or `none` entrance on its own, given without a preset. With a preset the attribute says the
# entrance too: the engine can't tell from CSS that a variable equal to the page's was set here, and the preset's own
# motion would win.
tip_motion_data <- function(motion, preset = NULL) {
  set <- unclass(motion)[intersect(names(tip_motion_parts), names(motion))]
  plain <- is.null(preset) || identical(preset, tip_preset_none())
  if (!is.null(set$enter) && set$enter %in% tip_motion_css_words() && plain) {
    set$enter <- NULL
  }
  if (!length(set)) {
    return(NULL)
  }
  names(set) <- unname(tip_motion_parts[names(set)])
  set
}

#' How a tip moves
#'
#' `r lifecycle::badge("experimental")`
#' Says how a tip enters, how it leaves, how fast, what happens between two items, and how long the pointer rests before
#' a tip shows. Give it to [tip_style()] as `motion =`, or alone as `style =`, which means the same. A part left out is
#' inherited: from the preset, the page, or the hovercraft tip engine's own motion, a fade. The nearer value wins, one
#' part at a time.
#'
#' `delay` does not reach the pulse of an item; `speed` does.
#'
#' A reader's reduced-motion setting always wins: a tip then only fades, very briefly, and `enter = "none"` shows it at
#' once.
#'
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param enter How a tip comes in: `"fade"`, `"slide"`, `"rise"`, `"scale"`, `"pop"` or `"none"`.
#' @param exit How it leaves: `"mirror"` (the reverse of how it came in), `"fade"` or `"none"`.
#' @param speed `"fast"`, `"normal"` or `"slow"`. It also sets how fast the pulse of an item beats (see the section
#'   on the pulse in [tip_style()]); the default speed leaves its times as they are.
#' @param across What happens when the pointer goes from one item to the next while a tip is open: `"jump"` to the next
#'   item, or `"glide"` there.
#' @param delay The milliseconds a pointer or focus rests on an item before its hint shows: a whole number
#'   from 0 to 800.
#'   A preset has a delay of its own, which this changes.
#' @returns A `hovercraft_motion` object, to give to [tip_style()] as `motion =`, or as `style =`.
#' @family tooltips
#' @examples
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the check",
#'   style = tip_motion(enter = "rise", speed = "fast")
#' )
#' tip_style("modern", motion = tip_motion(across = "glide"))
#' @export
tip_motion <- function(..., enter = NULL, exit = NULL, speed = NULL, across = NULL, delay = NULL) {
  call <- rlang::current_env()
  tip_check_dots(..., args = c("enter", "exit", "speed", "across", "delay"), class = "hovercraft_error_style")
  if (!is.null(delay)) {
    field <- tip_size_field("delay")
    tip_arg(
      checkmate::check_number(delay, finite = TRUE),
      "delay",
      paste0("Give one whole number from ", field$min, " to ", field$max, " (ms), or {.code NULL}."),
      call
    )
    if (delay != round(delay) || delay < field$min || delay > field$max) {
      tip_style_abort(
        c(
          "{.arg delay} is {.val {delay}}, which is not a whole number from {field$min} to {field$max}.",
          i = tip_escape(field$about)
        ),
        class = "hovercraft_error_style_range",
        call = call
      )
    }
    delay <- as.integer(delay)
  }
  new_tip_motion(list(
    enter = tip_motion_word(enter, "enter", "enter", call),
    exit = tip_motion_word(exit, "exit", "exit", call),
    speed = tip_motion_word(speed, "speed", "speed", call),
    across = tip_motion_word(across, "across", "across", call),
    delay = delay
  ))
}

#' @export
format.hovercraft_motion <- function(x, ...) {
  parts <- vapply(
    names(x),
    function(name) {
      value <- x[[name]]
      paste0(name, " = ", if (is.character(value)) encodeString(value, quote = "\"") else value)
    },
    ""
  )
  paste0("tip_motion(", paste(parts, collapse = ", "), ")")
}

#' @export
print.hovercraft_motion <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
