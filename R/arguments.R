# Argument checks. checkmate does the checking; a failed check becomes an error of this package's own class
# (`hovercraft_error_argument`) that names the argument, says what is wrong and says the fix, instead of checkmate's
# "Assertion on 'x' failed". `result` is what a checkmate `check_*()` gives: TRUE, or its message.

tip_arg <- function(result, arg, fix, call = rlang::caller_env()) {
  if (!isTRUE(result)) {
    tip_abort(
      c(paste0("{.arg ", arg, "} is not right: ", tip_escape(result)), i = fix),
      class = "hovercraft_error_argument",
      call = call
    )
  }
  invisible()
}

# Stops when `...` holds anything: it is there so a misspelt argument is an error, and `args` names the real ones.
tip_check_dots <- function(..., args, class = "hovercraft_error_argument", call = rlang::caller_env()) {
  if (...length()) {
    given <- ...names()
    given <- if (is.null(given)) rep("(unnamed)", ...length()) else ifelse(given == "", "(unnamed)", given)
    tip_abort(
      c(
        "{.arg ...} must be empty.",
        x = "Not an argument: {.val {given}}.",
        i = "The arguments are {.arg {args}}."
      ),
      class = class,
      call = call
    )
  }
  invisible()
}

tip_arg_string <- function(x, arg, min_chars = 1L, null_ok = FALSE, na_ok = FALSE, call = rlang::caller_env()) {
  fix <- paste0(
    "Give one ",
    if (min_chars > 0L) "non-empty ",
    "string",
    if (null_ok) ", or {.code NULL}",
    "."
  )
  tip_arg(checkmate::check_string(x, min.chars = min_chars, null.ok = null_ok, na.ok = na_ok), arg, fix, call)
}

# The words of a tip, as tip_on() and tip_update() take them: one string of markdown, or HTML the app author marks (a
# tag, a tag list or `HTML()` text, see R/html.R).
tip_arg_text <- function(x, arg = "text", call = rlang::caller_env()) {
  if (tip_is_html(x)) {
    return(invisible())
  }
  tip_arg_string(x, arg, min_chars = 0L, null_ok = TRUE, na_ok = TRUE, call = call)
}

tip_arg_flag <- function(x, arg, call = rlang::caller_env()) {
  tip_arg(checkmate::check_flag(x), arg, "Give {.code TRUE} or {.code FALSE}.", call)
}

tip_arg_list <- function(
  x,
  arg,
  min.len = 0L,
  null_ok = FALSE,
  fix = "Give a list with a different name for each value.",
  call = rlang::caller_env()
) {
  tip_arg(checkmate::check_list(x, names = "unique", min.len = min.len, null.ok = null_ok), arg, fix, call)
}

tip_arg_chars <- function(x, arg, null_ok = FALSE, call = rlang::caller_env()) {
  tip_arg(
    checkmate::check_character(x, any.missing = FALSE, min.len = 1L, null.ok = null_ok),
    arg,
    paste0("Give the names as a character vector", if (null_ok) ", or {.code NULL}", "."),
    call
  )
}

tip_arg_data <- function(x, arg, call = rlang::caller_env()) {
  tip_arg(checkmate::check_data_frame(x), arg, "Give a data frame.", call)
}

# A Shiny id, the same rule for every `id =` in the package: one non-empty string with no whitespace and no colon.
# Hyphens are fine, so an id made by `ns()` works. A colon is not: Shiny reads the part of an input's name after it as
# the input's type, so `a:b_pin` would ask for a handler of type `b_pin` and end the session. `null_ok`: `NULL` means no
# id.
tip_check_id <- function(x, arg = "id", null_ok = TRUE, call = rlang::caller_env()) {
  ok <- checkmate::test_string(x, min.chars = 1L, null.ok = null_ok) &&
    (is.null(x) || !grepl("[[:space:]:]", x))
  tip_arg(
    if (ok) TRUE else "Must be one non-empty string without whitespace or a colon.",
    arg,
    paste0(
      "Give one non-empty string with no spaces and no {.code :} (Shiny reads what follows a colon as the type of an ",
      "input), such as {.code \"scores\"}",
      if (null_ok) ", or {.code NULL}",
      "."
    ),
    call
  )
}

# The tag's own id is the base of the tip's Shiny inputs when `events` or a pin is given and the call gives no `id`, so
# it follows the rule of `tip_check_id()`.
tip_check_tag_id <- function(tag_id, call = rlang::caller_env()) {
  if (!checkmate::test_string(tag_id, min.chars = 1L) || grepl("[[:space:]:]", tag_id)) {
    tip_abort(
      c(
        "The tag's own id, {.val {tag_id}}, names the tip's Shiny inputs, and it has whitespace or a colon.",
        i = paste(
          "Give {.fn tip_on} an {.arg id} of its own (one string with no spaces and no {.code :}),",
          "or change the tag's id."
        )
      ),
      class = "hovercraft_error_argument",
      call = call
    )
  }
  invisible()
}

# Where a pinned tip of a table is drawn: floating beside its target (NULL or "float") or "in_place", a panel under the
# row. "float" is NULL: the checks and the page see one value.
tip_check_to <- function(x, arg = "to", call = rlang::caller_env()) {
  tip_arg(
    checkmate::check_choice(x, c("float", "in_place"), null.ok = TRUE),
    arg,
    "Give {.code \"float\"} or {.code NULL} for a tip that floats, or {.code \"in_place\"} for a panel under the row.",
    call
  )
  if (identical(x, "in_place")) x
}

# Where a tip shows: one of the engine's placements, or `NULL` for the page's choice.
tip_check_placement <- function(x, arg = "placement", call = rlang::caller_env()) {
  places <- unlist(tip_rules()$placement$values)
  tip_arg(
    checkmate::check_choice(x, places, null.ok = TRUE),
    arg,
    paste0("Give one of ", paste0("\"", places, "\"", collapse = ", "), ", or {.code NULL}."),
    call
  )
}

# ---- One value checker, by the contract's rule -----------------------------------------------------------------------

# A value of a setting, checked by its rule in the engine's page contract (tip.json): a row of `presets_fields` or of
# `settings`, or a rule of the same shape. The rule's `type` says how: `enum` takes one of its `values`; `boolean` takes
# TRUE or FALSE; `number` and `integer` take one whole number from `min` to `max` (R asks for the form a preset file
# holds, though a page setting may take decimals). A rule with `depends_on` ranges its number by another setting's
# value, given as `on`: `by_<depends_on>[[on]]` holds that value's range and says whether it is whole, and a value with
# none takes no number, so it warns and gives NULL. `what` names a value in the errors ("a join"), `class` is the
# error's own class, `unit` the number's unit. A rule with `depends_on` also takes `warning_class`, the class of the
# warning for a value that has no number: the caller names both classes, since they are documented and the engine's
# word for the setting must not form one. NULL is NULL: the setting is inherited. Gives the value, a whole number
# as an integer.
tip_check_value <- function(
  rule,
  x,
  arg,
  call,
  what = NULL,
  class = NULL,
  unit = "px",
  on = NULL,
  warning_class = NULL
) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.null(rule$depends_on)) {
    return(tip_check_value_by(rule, x, arg, call, unit, on, what, class, warning_class))
  }
  switch(
    rule$type,
    enum = tip_check_value_enum(rule, x, arg, call, what, class),
    boolean = {
      tip_arg(checkmate::check_flag(x), arg, "Give {.code TRUE}, {.code FALSE} or {.code NULL}.", call)
      x
    },
    tip_check_value_number(rule, x, arg, call, unit)
  )
}

tip_check_value_enum <- function(rule, x, arg, call, what, class) {
  tip_arg_string(x, arg, call = call)
  known <- unlist(rule$values)
  if (!x %in% known) {
    tip_style_abort(
      c(
        paste0("{.arg {arg}} is {.val {x}}, which is not ", what, "."),
        i = paste0("The choices are ", paste0("{.val ", known, "}", collapse = ", "), ".", tip_near(x, known))
      ),
      class = class,
      call = call
    )
  }
  x
}

# A whole number in the rule's range; the rule's sentence, without what it says of the page and tag setting, is the
# hint.
tip_check_value_number <- function(rule, x, arg, call, unit) {
  low <- rule$min
  high <- rule$max
  tip_arg(
    checkmate::check_number(x, finite = TRUE),
    arg,
    paste0("Give one whole number from ", low, " to ", high, " (", unit, "), or {.code NULL}."),
    call
  )
  if (x != round(x) || x < low || x > high) {
    tip_style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which is not a whole number from {low} to {high}.",
        i = tip_escape(sub(" Also a page and tag setting:.*$", "", rule$about %||% ""))
      ),
      class = "hovercraft_error_style_range",
      call = call
    )
  }
  as.integer(x)
}

# A number whose range is the one `on`, the value of the setting it depends on, gives it.
tip_check_value_by <- function(rule, x, arg, call, unit, on, what, class, warning_class) {
  parent <- rule$depends_on
  what <- what %||% paste0("a ", parent)
  tip_arg(
    checkmate::check_number(x, finite = TRUE),
    arg,
    paste0("Give one number (", unit, "), or {.code NULL} for the default size of ", what, "."),
    call
  )
  ranges <- rule[[paste0("by_", parent)]]
  part <- ranges[[on]]
  if (is.null(part)) {
    sized <- names(ranges)
    tip_warn(
      c(
        paste0("{.arg {arg}} is ignored: ", what, " of {.val {on}} has no size."),
        i = paste0("Give a size with ", what, " of ", paste0("{.val ", sized, "}", collapse = ", "), ".")
      ),
      class = warning_class,
      call = call
    )
    return(NULL)
  }
  whole <- isTRUE(part$whole)
  if (x < part$min || x > part$max || (whole && x != round(x))) {
    tip_style_abort(
      c(
        paste0("{.arg {arg}} is {.val {x}}, which ", what, " of {.val {on}} cannot take."),
        i = paste0(
          "A size for {.val {on}} is ",
          if (whole) "a whole number" else "a number (decimals allowed)",
          " from {part$min} to {part$max} (",
          unit,
          ")."
        )
      ),
      class = c("hovercraft_error_style_range", class),
      call = call
    )
  }
  if (whole) as.integer(x) else x
}
