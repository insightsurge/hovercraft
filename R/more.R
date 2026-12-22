# tip_more(): the long form of a tip and when it shows. The engine knows two moments, "pin" and "hover"; the third,
# "button", is hovercraft's own (inst/more/more.js): the long form waits in attributes of its own, and a "More" button
# in the tip, the M key (or, with "click", a click on the item) copies it onto the tag's engine attributes, which the
# engine draws again at once. Keeping the tip where it is when it grows or shrinks is the engine's job (0.58.0).

# What opens a tip's long form.
more_ons <- c("button", "hover", "pin", "click")
# How the More control looks.
more_looks <- c("button", "link")
# Where the More control goes.
more_places <- c("end", "start", "top")

#' The long form of a tip, and when it shows
#'
#' `r lifecycle::badge("experimental")`
#' Wraps the words of a tip's long form with the moment it shows, to give as `more` to [tip_on()] or [tip_spec()]. With
#' no `tip_more()`, `more = "words"` is the same as `more = tip_more("words")`: the tip is short, and a "More" button
#' in it opens the long form.
#'
#' With `on = "button"` (the default) a "More" button at the bottom of the short tip opens the long form in the same
#' tip, and a "Less" button closes it again. It does not pin (unless `pin = TRUE`, below), and needs no tip `pin` and
#' no `id`. The tip is short again the next time it opens. A pinned tip gets the same buttons. The M key opens and
#' closes the long form while the keyboard focus is on the tagged item or the pointer rests on it or on its open hint,
#' except while the focus is in a text field, where a letter is a letter. When the focus is on one item and the pointer
#' rests on another, the key acts on the item under the pointer, the tip the reader sees, not on one around it; a pinned
#' tip that holds the focus keeps the key. A tip that a tap or `tip_show()` opened does not take the key from the
#' pointer. It is a letter key that works from a hover, so a page switches it off for every reader with
#' `use_hovercraft(keys = c(more = FALSE))`; there is no switch for one reader. A tag with a long form announces the
#' key as `aria-keyshortcuts`. The tip stays open and on its side when it grows or shrinks, grows away from its item and
#' scrolls when there is no more room, instead of flipping to the other side; that is the engine's own behaviour
#' (0.58.0). The long form of a hint also scrolls once it is as tall as `tip_style(more_height = )` says; see
#' [tip_style()].
#'
#' `as` and `where` choose the look and the place of the control that opens the long form (only with `on = "button"`).
#' `as = "button"` (the default) is the small button in the bottom corner of the tip, at its end; `as = "link"` is an
#' italic, underlined text link at the bottom of the tip, at its start. `where` says the side, `"end"` or `"start"`,
#' and follows the reading direction, so the end is the right in English and the left in Arabic. `where = "top"` puts
#' More in the tip's top corner instead, as an icon button beside the pin button (beside Close in a pinned tip), with
#' the word of `label` or `labels` as its name for a screen reader; it cannot be a link. Button and link are the same
#' control to a keyboard and a screen reader: the link is a real `<button>` styled as a link, which says "button" and
#' "expanded" or "collapsed" to a screen reader, takes Enter and Space, and does not navigate; an `<a>` would need
#' `role = "button"` and its own key handling to do the same. It is a tab stop in a pinned tip, `M` and
#' `aria-keyshortcuts` work as for the button, and the words are still the ones of `label` and `labels`.
#'
#' With `on = "click"` a click on the tagged item opens and closes the long form, and the tip has no button. The item
#' should take keyboard focus (`tabindex = "0"` on a `<span>` or `<div>`), because the M key is the keyboard route:
#' it does the same, and the item announces it as `aria-keyshortcuts`. The long form is announced to a screen reader
#' when it opens; the item gets no `aria-expanded` and no role, since a click on a plain tag is not a control. The
#' tip must be open: a click that opens the tip (a first tap on a touch screen) only opens it, short, and the next
#' click opens or closes the long form (on a touch screen the engine closes the tip on a second tap, so use the
#' default button there). The click never pins, so `pin = "click"` with it is an error. A control, or a tag that
#' holds one (a button, an input, a link, a label ...), is refused, because a click on it has its own job, and so is
#' a table: a click on a row selects it. Use the default button there.
#'
#' With `pin = TRUE` the "More" button, and the M key, also pin the tip, so the long form stays; "Less" then only
#' closes the long form and the tip stays pinned. It needs a tip that can pin, the same as `on = "pin"`. With
#' `pin = FALSE` the button never pins: a pinned tip stays pinned when it opens its long form, and a long form that
#' holds an output still pins when the pointer rests in it (see `pin` in [tip_on()]). The default, `NULL`,
#' pins when the long form holds a Shiny output ([tip_output()]: a chart, a table, inputs) and the tip can pin, and
#' never pins otherwise. A hint is read-only: a click in it, on a chart's legend, a tab or a field, closes it, so
#' content to work with belongs in a pinned tip.
#'
#' With `on = "hover"` the long form shows at once, with the short one. With `on = "pin"` it shows when the tip is
#' pinned, so the tip must be able to pin: `tip_on(pin = TRUE)` with an `id`, or a row of [tip_table()] with
#' `tip_spec(pin = TRUE)`; without a pin it is an error.
#'
#' A tip that can pin and holds a long form says so in its hint, with a small line under the words, the cue: "More when
#' pinned" for `on = "pin"`, and "More" for a long form that is on show and holds something to press, such as a code
#' block to copy. `cue = FALSE` leaves the line out, for a tip whose own words already say there is more. A screen
#' reader does not hear it then either, so say it in the tip. The More button is not the cue, and stays.
#'
#' A tip that expands sends no Shiny input. A pinned tip drawn again, such as one that opens its long form, sends
#' `input$<id>_pin` with `state = "updated"`; the values of `state` may grow in a later version, so an app should
#' not assume it knows them all.
#'
#' @param content The words of the long form (markdown, with `{{ field }}` placeholders filled from the tip's record
#'   or, in a table, from the row), HTML you mark yourself `r lifecycle::badge("experimental")` (a tag, a tag list or
#'   `htmltools::HTML()` text, see "HTML" in [tip_text()]), or a [tip_template()]. `NA` and `""` mean no long form.
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param on When the long form shows: `"button"` (a "More" button opens it), `"hover"` (at once), `"pin"` (when the
#'   tip is pinned) or `"click"` (a click on the item opens it, with no button). `NULL`, the default, is `"button"`.
#'   `"click"` is not for a table, where a click selects a row.
#' @param label The words of the buttons, only with `"button"`: one string for the "More" button (the "Less" button
#'   keeps its word), or `c(more = "Show all", less = "Show less")`. `NULL` gives the built-in "More" and "Less". With
#'   `"hover"`, `"pin"` or `"click"` there is no button, so a `label` is an error. It beats the `more` and `less` words
#'   of `labels` (see [tip_on()] and [use_hovercraft()]) for this tip.
#' @param as How the control looks: `"button"` (a small button) or `"link"` (an italic text link). `NULL`, the default,
#'   is `"button"`. Only with `on = "button"`; with another moment there is no control, so it is an error.
#' @param where Where the control sits: `"end"` or `"start"` for that side of the bottom of the tip, in the reading
#'   direction, or `"top"` for an icon button in the tip's top corner. `NULL`, the default, puts a button at the end
#'   and a link at the start. `"top"` cannot go with `as = "link"`. Only with `on = "button"`.
#' @param pin `TRUE` makes the "More" button (and the M key) pin the tip as well as open its long form, so the long form
#'   stays. `FALSE` never pins. `NULL`, the default, pins when the long form holds a [tip_output()] and the tip can
#'   pin, and never pins otherwise. `TRUE` is only for `"button"`, and only on a tip that can pin: [tip_on()] with
#'   `pin = TRUE` and an `id`, or a row of [tip_table()] with `tip_spec(pin = TRUE)`.
#' @param cue `FALSE` leaves out the line in the hint that says a pinned tip has more to show. It also reaches the tips
#'   of tags inside this one: they have no line either, unless they set `cue = TRUE`. `NULL`, the default, shows the
#'   line where there is one, and takes the `FALSE` of a tag around it; `TRUE` always shows it where there is one. The
#'   words of the line are the `more_pinned` and `more` words of `labels` (see [use_hovercraft()]).
#' @returns An object of class `hc_more`, to give as `more` to [tip_on()] or [tip_spec()].
#' @family tooltips
#' @examples
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the checks.",
#'   more = tip_more("Takes about a minute on the full data.")
#' )
#'
#' # A click on the item opens the long form, and the More button pins the tip
#' tip_on(
#'   htmltools::tags$span("Run", tabindex = "0"),
#'   "Runs the checks.",
#'   more = tip_more("Takes about a minute.", on = "click")
#' )
#' tip_on(
#'   htmltools::tags$button("Run", id = "run"),
#'   "Runs the checks.",
#'   id = "run_tip",
#'   pin = TRUE,
#'   more = tip_more("Takes about a minute.", pin = TRUE)
#' )
#'
#' # The words say that a pin shows more, so the hint needs no "More when pinned" line under them
#' tip_on(
#'   htmltools::tags$button("Run", id = "run_details"),
#'   "Runs the checks. Pin for the details.",
#'   id = "run_details_tip",
#'   pin = TRUE,
#'   more = tip_more("Takes about a minute.", on = "pin", cue = FALSE)
#' )
#'
#' # A text link at the start of the bottom of the tip, instead of the button
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the checks.",
#'   more = tip_more("Takes about a minute.", as = "link")
#' )
#'
#' # The long form shows with the short one, and the buttons say other words
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the checks.",
#'   more = tip_more("Takes about a minute.", on = "hover")
#' )
#' tip_on(
#'   htmltools::tags$button("Run"),
#'   "Runs the checks.",
#'   more = tip_more("Takes about a minute.", label = c(more = "Details", less = "Fewer details"))
#' )
#' @export
tip_more <- function(content, ..., on = NULL, label = NULL, pin = NULL, as = NULL, where = NULL, cue = NULL) {
  call <- rlang::current_env()
  if (missing(content)) {
    hc_abort(
      c(
        "{.arg content} is missing: a {.fn tip_more} needs the words of the long form.",
        i = "Give the words, a {.fn tip_template}, or {.code NA} for no long form."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  check_dots(...)
  if (!content_ok(content)) {
    hc_abort(
      c(
        "{.arg content} must be a string, HTML or a {.fn tip_template}, not {.obj_type_friendly {content}}.",
        i = "Give the words of the long form, a {.fn tip_template}, or {.code NA} for no long form."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  check_one_of(on, more_ons, "on", call, ", or {.code NULL} for \"button\".")
  label <- check_more_label(label, on, call)
  pin <- check_more_pin(pin, on, call)
  as <- check_more_choice(as, "as", more_looks, on, call)
  where <- check_more_choice(where, "where", more_places, on, call)
  if (identical(where, "top") && identical(as, "link")) {
    hc_abort(
      c(
        "{.code where = \"top\"} puts More in the row of buttons in the tip's corner, which holds no link.",
        i = "Take {.arg as} out, or use {.code where = \"end\"} or {.code \"start\"}."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  check_argument(
    checkmate::check_flag(cue, null.ok = TRUE),
    "cue",
    "Give {.code FALSE} for no cue in the hint, {.code TRUE}, or {.code NULL} for the usual one.",
    call
  )
  options <- list(label = label, pin = pin, as = as, where = where, cue = cue)
  given <- !vapply(options, is.null, NA)
  if (any(given) && more_empty(content)) {
    first <- names(given)[given][[1]]
    hc_abort(
      c(
        paste0(
          "{.arg ",
          first,
          "} is about the long form, but {.arg content} is empty, so there is no long form."
        ),
        i = paste0("Give the words of the long form, or take {.arg ", first, "} out.")
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  structure(
    list(content = content, on = on, label = label, pin = pin, as = as, where = where, cue = cue),
    class = "hc_more"
  )
}

# `as` and `where` shape the control, so only the button moment has them; NULL is the default.
check_more_choice <- function(value, arg, choices, on, call = rlang::caller_env()) {
  check_one_of(value, choices, arg, call, ", or {.code NULL} for the default.")
  if (!is.null(value) && !is.null(on) && !identical(on, "button")) {
    hc_abort(
      c(
        "{.arg {arg}} shapes the control that opens the long form, but {.code on = \"{on}\"} has none.",
        i = "Take {.arg {arg}} out, or use {.code on = \"button\"}."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  value
}

# `pin = TRUE` is for the button (or the M key) that opens the long form: with another moment there is none, or the tip
# is pinned already. `NULL` is decided per tip (`more_pin_auto()`).
check_more_pin <- function(pin, on, call = rlang::caller_env()) {
  check_argument(
    checkmate::check_flag(pin, null.ok = TRUE),
    "pin",
    "Give {.code TRUE} to make the button pin the tip, {.code FALSE}, or {.code NULL} to pin when it holds an output.",
    call
  )
  if (isTRUE(pin) && !is.null(on) && !identical(on, "button")) {
    hc_abort(
      c(
        "{.arg pin} makes the button pin the tip, but {.code on = \"{on}\"} has no button.",
        i = "Take {.arg pin} out, or use {.code on = \"button\"}."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  pin
}

# Words that are NA or "" are no long form.
more_empty <- function(content) {
  html_empty(content) || (is.atomic(content) && length(content) == 1L && (is.na(content) || identical(content, "")))
}

# The words of the buttons as a named character vector (`more`, `less`), or NULL. One unnamed string is the "More" word.
check_more_label <- function(label, on, call = rlang::caller_env()) {
  if (is.null(label)) {
    return(NULL)
  }
  fix <- "Give one string, or {.code c(more = \"...\", less = \"...\")}, or {.code NULL} for the built-in words."
  if (is.character(label) && length(label) == 1L && is.null(names(label))) {
    names(label) <- "more"
  }
  ok <- checkmate::test_character(label, any.missing = FALSE, min.chars = 1L, min.len = 1L, max.len = 2L) &&
    !is.null(names(label)) &&
    all(names(label) %in% c("more", "less")) &&
    !anyDuplicated(names(label))
  check_argument(
    if (ok) TRUE else "Must be a string, or a named character vector with the names \"more\" and \"less\".",
    "label",
    fix,
    call
  )
  if (!is.null(on) && !identical(on, "button")) {
    hc_abort(
      c(
        "{.arg label} names the words of the buttons, but {.code on = \"{on}\"} has no button.",
        i = "Take {.arg label} out, or use {.code on = \"button\"}."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  label
}

# What `more` holds, whatever form it was given in: list(content, on, label, pin, as, where, cue). `on` is "button"
# unless `tip_more()` said; `as`, `where` and `cue` are NULL for the defaults.
more_unpack <- function(more) {
  if (inherits(more, "hc_more")) {
    return(list(
      content = more$content,
      on = more$on %||% "button",
      label = more$label,
      pin = more$pin,
      as = more$as,
      where = more$where,
      cue = more$cue
    ))
  }
  list(content = more, on = "button", label = NULL, pin = NULL, as = NULL, where = NULL, cue = NULL)
}

# Whether a long form needs a tip that can pin: `tip_more(on = "pin")` or `tip_more(pin = TRUE)`.
more_needs_pin <- function(more, on, pin) {
  !is.null(more) && (identical(on, "pin") || pin)
}


# What `tip_more(pin = NULL)`, the default, means for one tip: the "More" button pins the tip when its long form holds a
# Shiny output and the tip can pin, since a hint closes on a click in it (a chart's legend, a tab, a field). A `pin` the
# user gave stays as given.
more_pin_auto <- function(pin, on, has_output, can_pin) {
  if (!is.null(pin)) {
    return(pin)
  }
  identical(on, "button") && isTRUE(has_output) && isTRUE(can_pin)
}

# A click on the item opens the long form: refused where the click has its own job, with the same test as
# `pin = "click"`: a control, or a tag that holds one.
check_more_click <- function(tag, call = rlang::caller_env()) {
  found <- Filter(is_control, c(list(tag), tags_in(tag)))
  if (length(found)) {
    where <- control_where(tag, found)
    hc_abort(
      c(
        paste0(
          "{.code tip_more(on = \"click\")} cannot go on a tag that ",
          where,
          ": a click would open the long form, not use it."
        ),
        i = "Use the default {.code on = \"button\"}: the More button and the M key open it, and a click still works."
      ),
      class = "hc_error_more",
      call = call
    )
  }
  invisible()
}

# The attributes that hold the long form for the button, its words and its state, named after the engine's prefix.
more_attribute <- function(key) layer_name("more", key)

# The M key: used while the focus is on the tagged item or the pointer rests on it, never in a text field. A page can
# switch it off with `use_hovercraft(keys = )`; a reader has no switch.
more_key <- function() "m"

# The attributes a tip carries for its long form. The engine's own (`more`, `more_template`, `more_on`) for "hover" and
# "pin"; for "button" the long form waits in attributes the script reads, and the script puts it on the engine's when
# the reader asks (and for "click", where a click on the item asks). `template` is the name of the long form's
# template, `text` its plain words; `pin` makes the button pin the tip too; `as` and `where` are its look and side.
# `cue` is the engine's own for every moment: the long form a button opened is on the engine's attributes too.
more_values <- function(
  on,
  template = NULL,
  text = NULL,
  label = NULL,
  pin = FALSE,
  as = NULL,
  where = NULL,
  cue = NULL
) {
  values <- list()
  if (!is.null(cue)) {
    values[[engine_attribute("more_cue")]] <- if (cue) engine_contract()$more$cue$default else "none"
  }
  if (on %in% c("button", "click")) {
    if (!is.null(template)) {
      values[[more_attribute("held-template")]] <- template
    } else {
      values[[more_attribute("held")]] <- text
    }
    if (!is.null(label)) {
      values[[more_attribute("label")]] <- to_json(as.list(label))
    }
    if (pin) {
      values[[more_attribute("pin")]] <- "true"
    }
    if (!is.null(as)) {
      values[[more_attribute("as")]] <- as
    }
    if (!is.null(where)) {
      values[[more_attribute("where")]] <- where
    }
    if (identical(on, "click")) {
      values[[more_attribute("click")]] <- "true"
    }
    return(values)
  }
  if (!is.null(template)) {
    values[[engine_attribute("more_template")]] <- template
  } else {
    values[[engine_attribute("more")]] <- text
  }
  values[[engine_attribute("more_on")]] <- on
  values
}

# `aria-keyshortcuts` for a tip: P to pin and M for the long form's button, as the item announces them.
aria_keyshortcuts <- function(pin, more_button) {
  keys <- c(if (pin) toupper(pin_key()), if (more_button) toupper(more_key()))
  if (length(keys)) paste(keys, collapse = " ")
}

# The attribute is a list of space-separated tokens, and the page may have written some of them. The tokens of a value,
# or none.
key_tokens <- function(value) {
  if (is.null(value) || is.na(value)) {
    return(character(0))
  }
  tokens <- strsplit(trimws(as.character(value)), "[[:space:]]+")[[1]]
  tokens[nzchar(tokens)]
}

# The tokens of `keys` that the tag does not announce yet, as one value, or NULL: only hovercraft's own are added, once.
keys_to_add <- function(keys, tag) {
  new <- setdiff(key_tokens(keys), key_tokens(htmltools::tagGetAttribute(tag, "aria-keyshortcuts")))
  if (length(new)) paste(new, collapse = " ")
}

# The variables the More button reads: the theme's `more` block's, the shared accent and focus colours, and the width of
# the focus ring, which a preset sets and no theme does. The button sits beside the tip box, not in it, so more.js
# copies them from the box, where a theme given to one tag sets them.
more_look <- function() {
  props <- union(helper_props("rect"), helper_props("font"))
  props <- Filter(function(prop) is.null(part_props[[prop]]$only), props)
  shared <- vapply(c("accent", "focus"), function(prop) part_var(NULL, prop), "")
  unname(c(vapply(props, part_var, character(1), block = "more"), shared, paste0(shared[["focus"]], "-width")))
}

# The More layer's script and style sheet, with the names they read.
more_dependency <- function() {
  attrs <- engine_contract()$attributes
  config <- list(
    attributes = list(
      more = attrs$more,
      more_template = attrs$more_template,
      more_on = attrs$more_on,
      open = attrs$open,
      part = attrs$part,
      held = more_attribute("held"),
      held_template = more_attribute("held-template"),
      label = more_attribute("label"),
      pin_too = more_attribute("pin"),
      click = more_attribute("click"),
      as = more_attribute("as"),
      where = more_attribute("where"),
      state = more_attribute("state"),
      room = more_attribute("room"),
      id = engine_attribute("id"),
      keysOff = keys_off_attribute()
    ),
    events = event_config(),
    css = engine_names()$css,
    global = engine_names()$global,
    key = more_key(),
    labels = as.list(label_defaults()[c("more", "less")]),
    look = more_look()
  )
  asset_dependency(
    "hc-more",
    "more",
    script = "more.js",
    stylesheet = "more.css",
    meta = config_meta("more", config)
  )
}
