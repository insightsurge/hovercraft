# The icons of a tip's own buttons: the pin button, Close and More. The engine draws its own, and takes others, as HTML
# keyed by button, from a setting of a scope (`tooltip_icons`), the nearest scope winning, as it takes the words
# (R/labels.R). Icons are look, so a user changes them with `tip_toolbar(icons = )`, and they travel wherever a style
# goes. R checks that each is a tag, renders it and writes it as data; the page script (inst/runtime/runtime.js)
# hands it
# to the engine.

# The buttons tip_toolbar(icons = ) gives an icon: R's route for each, among the icon keys of the engine's page contract
# (tip.json), which a key leaves when the engine drops it. The contract also names the icon of a title, which
# tip_title(icon = ) sets instead (see check_title_icon() and template_title_icon()). test-engine.R fails on a
# key of the contract with no route in either place.
icon_buttons <- c("pin", "close", "more")

# The tip's buttons whose icon can be set, as the engine names them.
icon_keys <- function() intersect(icon_buttons, unlist(engine_contract()$icons$keys))

icon_title <- "title"

# The title's icon, if the engine takes one.
title_icon_key <- function() intersect(icon_title, unlist(engine_contract()$icons$keys))

# Renders one icon tag (or HTML/SVG) to HTML and dependencies, calling `on_bad(reason, icon)` for a wrong type or
# blank output.
render_icon <- function(icon, on_bad) {
  if (!marker_is_icon(icon)) {
    on_bad("type", icon)
  }
  rendered <- htmltools::renderTags(icon)
  html <- as.character(rendered$html)
  if (!nzchar(trimws(html))) {
    on_bad("blank", icon)
  }
  list(html = html, dependencies = rendered$dependencies)
}

# The attribute that holds a scope's icons as JSON, named as the one for the words is.
icons_attribute <- function() paste0("data-", engine_names()$prefix, "-icons")

# The icons as list(html = named list of HTML strings, dependencies = list), or NULL for none. A named list whose names
# are buttons and whose values are tags, as `tip_marker(icon = )` takes them.
check_icons <- function(icons, arg = "icons", call = rlang::caller_env()) {
  if (is.null(icons)) {
    return(NULL)
  }
  keys <- icon_keys()
  abort <- function(message) {
    hc_abort(
      c(
        message,
        i = paste0(
          "Give a named list of icon tags, such as {.code list(pin = bsicons::bs_icon(\"pin\"))}, keyed ",
          "{.val {keys}}, or {.code NULL} for the built-in icons."
        )
      ),
      class = "hc_error_icons",
      call = call,
      .envir = parent.frame()
    )
  }
  # A single tag is a list itself, so it is told apart first.
  if (marker_is_icon(icons) || !is.list(icons) || !length(icons)) {
    abort("{.arg {arg}} must be a named list of icon tags, not {.obj_type_friendly {icons}}.")
  }
  given <- names(icons)
  if (is.null(given) || !all(nzchar(given)) || anyDuplicated(given)) {
    abort("{.arg {arg}} needs a name for each icon, each name once.")
  }
  unknown <- setdiff(given, keys)
  if (length(unknown)) {
    abort("{.arg {arg}} has a name that is no button with an icon: {.val {unknown}}.")
  }
  rendered <- lapply(given, function(name) {
    render_icon(icons[[name]], function(reason, x) {
      if (identical(reason, "type")) {
        abort("The {.val {name}} icon is {.obj_type_friendly {icons[[name]]}}, not a tag.")
      }
      abort("The {.val {name}} icon draws nothing, which would leave the button blank.")
    })
  })
  names(rendered) <- given
  list(
    html = lapply(rendered, function(one) one$html),
    dependencies = unlist(lapply(unname(rendered), function(one) one$dependencies), recursive = FALSE)
  )
}

# One title icon as list(html = list(title = string), dependencies = list or NULL), or NULL for default. FALSE becomes
# the empty string for the title key only, which overrides a preset's title icon in the engine.
check_title_icon <- function(icon, arg = "icon", call = rlang::caller_env()) {
  if (is.null(icon)) {
    return(NULL)
  }
  key <- title_icon_key()
  if (isFALSE(icon)) {
    return(list(html = stats::setNames(list(""), key), dependencies = NULL))
  }
  one <- render_icon(icon, function(reason, x) {
    message <- if (identical(reason, "type")) {
      "{.arg {arg}} must be an icon tag, {.code FALSE} for no icon, or {.code NULL}, not {.obj_type_friendly {icon}}."
    } else {
      "{.arg {arg}} draws nothing, which would leave the title icon blank."
    }
    hc_abort(
      c(
        message,
        i = paste0(
          "Give an icon tag such as {.code bsicons::bs_icon(\"graph-up\")} or ",
          "{.code htmltools::HTML(\"<svg>...</svg>\")}, ",
          "{.code FALSE} for no icon, or {.code NULL} to leave the preset's icon."
        )
      ),
      class = "hc_error_argument",
      call = call
    )
  })
  list(html = stats::setNames(list(one$html), key), dependencies = one$dependencies)
}

# The title icon setting carried by a template's title block, or NULL when no title block sets one. Stops with a
# classed error if more than one title block sets an icon.
template_title_icon <- function(template, call = rlang::caller_env()) {
  found <- Filter(Negate(is.null), lapply(template, attr, which = "icon", exact = TRUE))
  if (!length(found)) {
    return(NULL)
  }
  if (length(found) > 1L) {
    hc_abort(
      c(
        paste0(
          "A template can set only one title icon per tip; ",
          "found {length(found)} {.fn tip_title} blocks with {.arg icon}."
        ),
        i = "Give {.arg icon} to one {.fn tip_title} block in the template."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  found[[1L]]
}

# A tag's style attributes and dependencies with a template's title icon merged underneath the style's icons (the
# style wins key by key).
style_with_title_icon <- function(style, title_icon, call = rlang::caller_env()) {
  look <- style_tag(style, call = call)
  if (is.null(title_icon)) {
    return(look)
  }
  merged <- icons_over(style$icons, title_icon)
  look$attribs[[icons_attribute()]] <- to_json(merged$html)
  look$deps <- c(look$deps, title_icon$dependencies)
  look
}

# The icons of two styles, the nearer winning one button at a time; either may be NULL.
icons_over <- function(near, far) {
  if (is.null(near) || is.null(far)) {
    return(near %||% far)
  }
  html <- far$html
  html[names(near$html)] <- near$html
  list(html = html, dependencies = c(far$dependencies, near$dependencies))
}
