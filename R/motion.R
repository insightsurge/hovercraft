# tip_motion(): how a tip moves, as a part of a style. The words and the delay's range come from the engine's page
# contract, tip.json; its `move` key is `across` in R.

# The attribute that holds a tip's entrance motion.
motion_attribute_name <- function() layer_name("runtime", "motion")

# The parts of a motion, by their R names, and the engine's key where it differs.
motion_parts <- c(enter = "enter", exit = "exit", speed = "speed", across = "move")

# The words a part of a motion takes.
motion_words <- function(part) unlist(size_field("motion")$keys[[motion_parts[[part]]]]$values)

# The entrances that --<prefix>-tip-motion, the engine's CSS variable, can carry.
motion_css_words <- function() unlist(size_field("motion")$values)

# One word of a motion, checked against the contract.
motion_word <- function(x, part, arg, call) {
  what <- if (identical(part, "enter")) "a motion" else "a choice for it"
  rule <- list(type = "enum", values = motion_words(part))
  check_value(rule, x, arg, call, what = what, class = "hc_error_style_motion")
}

# The object `tip_motion()` returns: only what was given.
new_tip_motion <- function(parts) {
  structure(Filter(Negate(is.null), parts), class = "hc_motion")
}

# Two objects of parts as one list: the nearer one's parts, then the farther one's that it does not name.
parts_over <- function(near, far) c(unclass(far)[setdiff(names(far), names(near))], unclass(near))

# `near` over `far`, part by part. Either may be NULL.
motion_over <- function(near, far) {
  if (is.null(near) || is.null(far)) {
    return(near %||% far)
  }
  parts <- parts_over(near, far)
  new_tip_motion(parts[intersect(c(names(motion_parts), "delay"), names(parts))])
}

# What the engine's motion setting takes from the attribute, by its own keys, or NULL where the CSS variable says it
# all: a `fade`, `slide` or `none` entrance on its own. A tag's variable equal to the page's still counts as set there,
# through the set marker R writes on the tag.
motion_data <- function(motion) {
  set <- unclass(motion)[intersect(names(motion_parts), names(motion))]
  if (!is.null(set$enter) && set$enter %in% motion_css_words()) {
    set$enter <- NULL
  }
  if (!length(set)) {
    return(NULL)
  }
  names(set) <- unname(motion_parts[names(set)])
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
#' @returns A `hc_motion` object, to give to [tip_style()] as `motion =`, or as `style =`.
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
  check_dots(..., class = "hc_error_style")
  delay <- check_value(size_field("delay"), delay, "delay", call, unit = "ms")
  new_tip_motion(list(
    enter = motion_word(enter, "enter", "enter", call),
    exit = motion_word(exit, "exit", "exit", call),
    speed = motion_word(speed, "speed", "speed", call),
    across = motion_word(across, "across", "across", call),
    delay = delay
  ))
}

#' @export
format.hc_motion <- function(x, ...) {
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
print.hc_motion <- print_format
