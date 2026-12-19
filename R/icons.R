# The icons of a tip's own buttons: the pin button, Close and More. The engine draws its own, and takes others, as HTML
# keyed by button, from a setting of a scope (`tooltip_icons`), the nearest scope winning, as it takes the words
# (R/labels.R). Icons are look, so a user changes them with `tip_toolbar(icons = )`, and they travel wherever a style
# goes. R checks that each is a tag, renders it and writes it as data; the page script (inst/runtime/runtime.js)
# hands it
# to the engine.

# The buttons tip_toolbar(icons = ) gives an icon: R's route for each, among the icon keys of the engine's page contract
# (tip.json), which a key leaves when the engine drops it. The contract also names the icon of a title, which no R
# function sets yet: it waits for its own argument. test-engine.R fails on a key of the contract with no route here.
tip_icon_buttons <- c("pin", "close", "more")

tip_icon_keys <- function() intersect(tip_icon_buttons, unlist(tip_contract()$icons$keys))

# The attribute that holds a scope's icons as JSON, named as the one for the words is.
tip_icons_attribute <- function() paste0("data-", tip_names()$prefix, "-icons")

# The icons as list(html = named list of HTML strings, dependencies = list), or NULL for none. A named list whose names
# are buttons and whose values are tags, as `tip_marker(icon = )` takes them.
tip_check_icons <- function(icons, arg = "icons", call = rlang::caller_env()) {
  if (is.null(icons)) {
    return(NULL)
  }
  keys <- tip_icon_keys()
  abort <- function(message) {
    tip_abort(
      c(
        message,
        i = paste0(
          "Give a named list of icon tags, such as {.code list(pin = bsicons::bs_icon(\"pin\"))}, keyed ",
          "{.val {keys}}, or {.code NULL} for the built-in icons."
        )
      ),
      class = "hovercraft_error_icons",
      call = call,
      .envir = parent.frame()
    )
  }
  # A single tag is a list itself, so it is told apart first.
  if (tip_marker_is_icon(icons) || !is.list(icons) || !length(icons)) {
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
  wrong <- given[!vapply(icons, tip_marker_is_icon, logical(1))]
  if (length(wrong)) {
    abort("The {.val {wrong[[1]]}} icon is {.obj_type_friendly {icons[[wrong[[1]]]]}}, not a tag.")
  }
  rendered <- lapply(icons, htmltools::renderTags)
  blank <- given[!nzchar(trimws(vapply(rendered, function(one) as.character(one$html), "")))]
  if (length(blank)) {
    abort("The {.val {blank[[1]]}} icon draws nothing, which would leave the button blank.")
  }
  list(
    html = lapply(rendered, function(one) as.character(one$html)),
    dependencies = unlist(lapply(unname(rendered), function(one) one$dependencies), recursive = FALSE)
  )
}

# The icons of two styles, the nearer winning one button at a time; either may be NULL.
tip_icons_over <- function(near, far) {
  if (is.null(near) || is.null(far)) {
    return(near %||% far)
  }
  html <- far$html
  html[names(near$html)] <- near$html
  list(html = html, dependencies = c(far$dependencies, near$dependencies))
}
