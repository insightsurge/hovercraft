# tip_on(pin = ): a tip that a reader can keep open. The engine pins a tagged item (its `pin` attribute) and draws the
# pinned tip with its own close button, and draws the pin button in the hint's corner once the page's
# `tooltip_pin_handle` setting is on (inst/runtime/runtime.js). hovercraft adds what the engine leaves to its host
# (inst/pin/pin.js): a pin key. The engine's pin value `manual` is an item that pins only when told,
# so a click on it, a key or a tap on it never pins, and a table row can be selected without a pin; the corner button
# and the pin key tell it. A pin `"click"` is the engine's classic pin, where a click on the item pins it too.

# The attribute value for the argument, or NULL for no pin: TRUE is the engine's `manual`; "click" is the classic pin,
# which the engine takes for any other value.
check_pin <- function(pin, call = rlang::caller_env()) {
  if (is.null(pin)) {
    return(NULL)
  }
  ok <- checkmate::test_flag(pin) || checkmate::test_string(pin, pattern = "^click$")
  check_argument(
    if (ok) TRUE else "Must be `NULL`, `FALSE`, `TRUE` or \"click\".",
    "pin",
    "Give {.code FALSE} for no pin, {.code TRUE} to pin by the corner button and the pin key, or {.code \"click\"}.",
    call
  )
  if (isFALSE(pin)) {
    NULL
  } else if (isTRUE(pin)) {
    "manual"
  } else {
    "true"
  }
}

# A pin needs an id: it is the Shiny id of the pin and copy inputs and the id the engine names the pinned tip by.
check_pin_id <- function(effective_id, call = rlang::caller_env()) {
  if (is.null(effective_id)) {
    hc_abort(
      c(
        "{.arg pin} needs an id, and the tag has none.",
        i = "Give {.fn tip_on} an {.arg id}, or the tag an {.code id} of its own."
      ),
      class = "hc_error_pin",
      call = call
    )
  }
  invisible()
}

# The tags the engine does not pin, because their own click does something else (tip.json, `refused`): a link, a submit
# or reset button, a field, a summary, a label, an editable tag. The engine would say so on the console and show a hint;
# a message at build time says it first. The contract lists them as CSS selectors; the R side reads the few forms they
# take: a tag name, `[attribute]` and `[attribute="value"]` after it, and one `:not([...])`.
pin_refused <- function(tag) {
  any(vapply(unlist(engine_contract()$refused), selector_matches, NA, tag = tag))
}

# Whether a tag matches one selector of the forms above. Values are compared without case, as a browser compares a
# button's `type`. A selector of another form stops: a new form in the contract needs a reader here.
selector_matches <- function(selector, tag) {
  form <- "^([a-z]*)((?:\\[[^]]+\\])*)(?::not\\((\\[[^]]+\\])\\))?$"
  parts <- regmatches(selector, regexec(form, selector, perl = TRUE))[[1]]
  if (!length(parts)) {
    hc_abort(
      c(
        "The hovercraft tip engine refuses to pin {.val {selector}}, a selector this hovercraft cannot read.",
        i = "Update hovercraft to the version made for this copy of the engine."
      ),
      class = "hc_error_pin",
      call = NULL
    )
  }
  attrs <- regmatches(parts[[3]], gregexpr("\\[[^]]+\\]", parts[[3]]))[[1]]
  (!nzchar(parts[[2]]) || identical(tag$name, parts[[2]])) &&
    all(vapply(attrs, attribute_matches, NA, tag = tag)) &&
    (!nzchar(parts[[4]]) || !attribute_matches(parts[[4]], tag))
}

# `[name]` or `[name="value"]` on a tag.
attribute_matches <- function(test, tag) {
  test <- sub("^\\[(.*)\\]$", "\\1", test)
  name <- sub("=.*$", "", test)
  value <- htmltools::tagGetAttribute(tag, name)
  if (is.null(value)) {
    return(FALSE)
  }
  !grepl("=", test, fixed = TRUE) ||
    identical(tolower(as.character(value)), tolower(gsub("^\"|\"$", "", sub("^[^=]*=", "", test))))
}

# Refuses `pin` on a tag whose own click does something else.
check_pin_tag <- function(tag, call = rlang::caller_env()) {
  if (pin_refused(tag)) {
    hc_abort(
      c(
        "{.arg pin} is given, but a {.code <{tag$name}>} tag cannot pin: its own click does something else.",
        i = "Put the tip on a button that does not submit a form, or on a {.code <div>} or {.code <span>} around it."
      ),
      class = "hc_error_pin",
      call = call
    )
  }
  invisible()
}

# `pin = "click"` makes a click on the item pin it, which would take a control's own click. A control, or a tag that
# holds one, takes `pin = TRUE` instead, and the tip's pin button and key do the pinning.
# The roles the engine treats as a control that acts (its own list), so a tag with one of them takes `pin = TRUE` and
# the default `tip_more()`, whatever the tag is.
control_roles <- function() {
  c(
    "button",
    "tab",
    "link",
    "menuitem",
    "menuitemcheckbox",
    "menuitemradio",
    "option",
    "treeitem",
    "checkbox",
    "radio",
    "switch"
  )
}

# Whether a tag is a control, one a click or typing already acts on.
is_control <- function(tag) {
  role <- tolower(as.character(htmltools::tagGetAttribute(tag, "role") %||% ""))
  if (any(strsplit(trimws(role), "[[:space:]]+")[[1]] %in% control_roles())) {
    return(TRUE)
  }
  type <- tolower(as.character(htmltools::tagGetAttribute(tag, "type") %||% ""))
  editable <- htmltools::tagGetAttribute(tag, "contenteditable")
  switch(
    tag$name,
    button = ,
    select = ,
    textarea = ,
    summary = ,
    label = TRUE,
    input = !identical(type, "hidden"),
    a = !is.null(htmltools::tagGetAttribute(tag, "href")),
    !is.null(editable) && !identical(tolower(as.character(editable)), "false")
  )
}

# Refuses `pin = "click"` where the click already has a job.
check_pin_click <- function(tag, call = rlang::caller_env()) {
  if (pin_refused(tag)) {
    hc_abort(
      c(
        "{.code pin = \"click\"} is given, but a {.code <{tag$name}>} tag cannot pin: its click does something else.",
        i = "Put the tip on a {.code <div>} or {.code <span>} around it, and give that {.code pin = TRUE}."
      ),
      class = "hc_error_pin",
      call = call
    )
  }
  found <- Filter(is_control, tags_in(tag))
  if (length(found)) {
    where <- if (is_control(tag)) "is a control" else paste0("holds a control, a {.code <", found[[1]]$name, ">}")
    hc_abort(
      c(
        paste0("{.code pin = \"click\"} cannot go on a tag that ", where, ": a click would pin it, not use it."),
        i = "Use {.code pin = TRUE}: the pin button in the tip's corner and the pin key pin it; a click still works."
      ),
      class = "hc_error_pin",
      call = call
    )
  }
  invisible()
}

# The pin key: one letter, used while the focus is on the tagged item or the pointer rests on it, never in a field. A
# page can switch it off with `use_hovercraft(keys = )`; a reader has no switch. The tagged item announces it
# (`aria-keyshortcuts`) where a keyboard and a screen reader meet the item; the layer listens for it.
pin_key <- function() "p"

# The pin layer's script and style sheet, with the names they read.
pin_dependency <- function() {
  config <- list(
    attributes = list(
      pin = engine_attribute("pin"),
      open = engine_contract()$attributes$open,
      part = engine_contract()$attributes$part,
      id = engine_attribute("id"),
      keysOff = keys_off_attribute()
    ),
    events = list(hint = engine_contract()$events$hint$name, tip = engine_contract()$events$tip$name),
    global = engine_names()$global,
    css = engine_names()$css,
    output = output_class(),
    key = pin_key()
  )
  # The names are data in a <meta>, which inst/pin/pin.js reads when it loads; no inline script starts it.
  htmltools::htmlDependency(
    name = "hc-pin",
    version = as.character(getNamespaceVersion("hovercraft")),
    src = "pin",
    package = "hovercraft",
    script = "pin.js",
    stylesheet = "pin.css",
    meta = list("hc-pin-config" = meta_value(config)),
    all_files = FALSE
  )
}

# How many pinned tips the app keeps: one whole number in the engine's range (`parts$pins` in its page contract, 1 to
# 10), as an integer.
check_max_pins <- function(x, arg = "max_pins", call = rlang::caller_env()) {
  pins <- engine_contract()$parts$pins
  ok <- checkmate::test_int(x, lower = pins$min, upper = pins$max, tol = 0)
  check_argument(
    if (ok) TRUE else paste0("Must be one whole number from ", pins$min, " to ", pins$max, "."),
    arg,
    paste0(
      "Give how many pinned tips stay open at once, from ",
      pins$min,
      " (the default) to ",
      pins$max,
      ", the engine's cap."
    ),
    call
  )
  as.integer(x)
}

# The letter keys a tip has: the names, in order, of those switched off. TRUE is none off, FALSE all, and a named
# logical vector one switch each; a key left out stays on.
letter_keys <- function() c("pin", "more")

# The attribute on the page's root that lists the keys switched off, named after the engine's prefix like the others.
keys_off_attribute <- function() paste0("data-", engine_names()$prefix, "-keys-off")

# `keys =` of use_hovercraft() as the letter keys to switch off.
check_keys <- function(keys, call = rlang::caller_env()) {
  if (checkmate::test_flag(keys) && is.null(names(keys))) {
    return(if (isTRUE(keys)) character() else letter_keys())
  }
  named <- is.logical(keys) && length(keys) > 0L && !anyNA(keys) && !is.null(names(keys)) && all(nzchar(names(keys)))
  ok <- named && !anyDuplicated(names(keys)) && all(names(keys) %in% letter_keys())
  check_argument(
    if (ok) TRUE else "Must be `TRUE`, `FALSE`, or a named logical vector such as `c(pin = FALSE)`.",
    "keys",
    paste0(
      "Give {.code TRUE} for every key, {.code FALSE} for none, or one switch per key, named ",
      paste0("{.val ", letter_keys(), "}", collapse = " or "),
      "; a key left out stays on."
    ),
    call
  )
  letter_keys()[letter_keys() %in% names(keys)[!keys]]
}

# The number of pins in a dependency of its own, named by the number: htmltools keeps one dependency of a name, so two
# numbers are two dependencies, and the runtime script sees both and warns when they differ.
max_pins_dependency <- function(max_pins) {
  gen_dependency(paste0("hc-max-pins-", max_pins), ops = list(list(op = "maxPins", value = max_pins)))
}

# The keys to switch off, as data for the page.
keys_dependency <- function(off) {
  name <- paste0("hc-keys-", if (length(off)) paste(off, collapse = "-") else "none")
  gen_dependency(name, ops = list(list(op = "keys", off = as.list(off))))
}

# A table's own count of pins, by the table's id as the inputs know it.
table_pins_dependency <- function(id, max) {
  gen_dependency(
    paste0("hc-pins-", substr(rlang::hash(list(id, max)), 1L, 12L)),
    ops = list(list(op = "tablePins", id = id, max = max))
  )
}
