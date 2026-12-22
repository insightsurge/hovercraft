# What a page is given to draw tips: use_hovercraft(), the dependencies every tag with a tip attaches, and the config
# the runtime dependency carries to the page's scripts. It reads every layer, so it sits above the core.

#' The hovercraft tip engine as an HTML dependency
#'
#' `keys` and `labels` are `r lifecycle::badge("experimental")`.
#' The engine's script and CSS, ready to add to a page. [tip_on()] and [tip_define()] attach it for you; use this when
#' you build the page's head yourself, or to give the page a look. The dependency is versioned with the engine, not
#' with this package. The engine reads Bootstrap's colours where the page has them (bslib), and plain colours otherwise.
#' Which names on the page your own CSS and JavaScript may rely on, and which are internal, is in the section "What is
#' public on the page" of the
#' [README](https://github.com/insightsurge/hovercraft#what-is-public-on-the-page).
#'
#' @param style A style object is `r lifecycle::badge("experimental")`.
#'   How the tips look on the whole page, or `NULL` (the default) to take the page's own bslib variables,
#'   so a page with a `bslib::bs_theme()` follows it, light and dark, with nothing more. One of:
#'   * a preset name from [tip_presets()], such as `"sober"`;
#'   * a [tip_style()], which bundles a preset, a theme, a class for the tip box, its buttons area, its join, and its
#'     motion and size;
#'   * one part of a style, read as `tip_style(<part>)`: a [tip_theme()], a [tip_motion()], a [tip_toolbar()], a
#'     [tip_join()], or a [bslib::bs_theme()], read through its
#'     variables (bslib 0.6.0 or later). The tip is a shade of the page: its fill is the theme's tertiary background
#'     and its words the theme's text colour, with the border colour, corner and font.
#'
#'   A tag's own `style` (see [tip_on()]) beats the page's, and a value set nearer wins, value by value. A named
#'   list is not taken: give `tip_theme()` the roles, or `tip_style(theme = list(...))` a list of roles or of CSS
#'   variables such as `list("--hc-tip-bg" = "#1b3a6b")`. A string that holds `:` or `;` is not a style: it
#'   looks like CSS, and `style` takes no CSS.
#'
#' @section A style for every page:
#' `options(hovercraft.style = )` gives every page of an app the same look with no `use_hovercraft()` in its UI, as
#' `options(reactable.theme = )` does for `reactable()` tables. It takes what `style` takes. It is read when [tip_on()]
#' builds a tag, so set it before the UI is built: at the top of `app.R` or in `global.R`. `use_hovercraft(style = )`
#' beats it, part by part (a page call that sets only a theme keeps the option's preset), and a tag's own `style` beats
#' both. A page call that gives a preset gives the page's whole look: what the option set and the page leaves out (its
#' theme, sizes, motion, toolbar and icons) gives way to that preset. A bad value stops the first [tip_on()] with an
#' error that names the option, and a contrast warning comes once for each value. It is
#' `r lifecycle::badge("experimental")`.
#'
#' @param max_pins How many pinned tips the app keeps open, a whole number
#'   from 1 to 10; the default, `1`, is one at a time. At the limit the oldest pin closes when a new one opens.
#'   Give it once, in the app's UI: a second `use_hovercraft()` with another number is seen by the page, which
#'   warns in the browser's console and keeps the first (a call that leaves `max_pins` out says nothing, so give it
#'   explicitly, even `1`, to be seen). A [tip_table()] with its own `max_pins` has its own count, outside this
#'   one. All the pins open together, the app's and the tables', cannot pass 10, the engine's cap. On a viewport
#'   narrower than 600 pixels the engine shows a pin as a bottom sheet and keeps one at a time, so `max_pins = 3`
#'   means one there.
#' @param keys `r lifecycle::badge("experimental")` The letter keys of a tip: `TRUE` (the default) for all, `FALSE` for
#'   none, or a named logical vector with one switch per key, `c(pin = FALSE)` or `c(more = FALSE)`; a key left out
#'   stays on. `pin` is the key that pins the tagged item (P), which works while the focus is on the item or the
#'   pointer rests on it, and never inside a field; `more` is the key that opens a tip's long form (M), which
#'   `tip_more()` adds. Both work from a hover, so this is the page's switch: it turns a key off for every reader,
#'   and there is no switch for one reader. Escape always closes a tip, but with the focus in a field of a pinned tip
#'   or in a list that is open there, the first Escape is the field's (a `selectize` closes its list) and the second
#'   closes the tip. Switching `pin` off takes the key's announcement (`aria-keyshortcuts`) off the items too; the pin
#'   button stays. Give it once: a second `use_hovercraft(keys = )` that differs warns in the console and the first
#'   holds.
#'
#' @param labels `r lifecycle::badge("experimental")` The words the tips show themselves on the whole page, or `NULL`
#'   (the default) for the built-in ones. A named character vector, such as `c(copy = "Copy code", close = "Dismiss")`;
#'   a word left out keeps its built-in one. The keys, with their built-in words, are `r label_help()`. Four keys
#'   take placeholders, which the page fills in: `pinned` takes `{label}` (the name of the item), `code_line` takes
#'   `{first}` (the first line of the code) and `code_lines` and `code_lines_empty` take `{n}` (the number of lines;
#'   `code_lines` takes `{first}` too); other braces stay as written. An unknown key, an empty or blank word, or a value
#'   that is not words stops with an error; the unknown key's error lists the keys. A tag's own `labels` (see
#'   [tip_on()]) beat the page's, key by key, and `tip_more(label = )` beats both for the buttons of one tip. Unlike
#'   `keys`, where the first call holds, a second `use_hovercraft(labels = )` adds its words to the first, and a key
#'   that both give takes the later one. Useful for a page in another language.
#'
#' @returns A [htmltools::tagList()] of [htmltools::htmlDependency()] objects, which prints nothing in a knitted
#'   page: the engine's script and style sheet, then
#'   `hc-style-option` while `options(hovercraft.style = )` is set, then, with a `style` that sets something,
#'   `hc-style`, which holds the page's theme CSS and sets the page's preset, class and join as the
#'   engine's attributes on the page, with its icons and motion, with a `max_pins`, `keys` or `labels` that
#'   is given one of their own, and last
#'   `hc-runtime`, which starts the engine and the layers (the names of these dependencies are internal and may
#'   change). Put it
#'   once in the page's UI, for example `bslib::page_fluid(use_hovercraft(style = "sober"), ...)`.
#'
#'   Nothing in them is inline script or style: they are files and data, so a page served with
#'   `Content-Security-Policy: script-src 'self'; style-src 'self'` works. A style sheet that is made from a theme is
#'   data too, which a script applies as a constructed style sheet; it comes after the page's own style sheets in the
#'   cascade. The scripts read their names and [tip_define()]'s templates from JSON, which a browser does not run, and
#'   set styles through the browser's style object, which a policy on inline markup does not cover. Every dependency is
#'   a folder of the installed package, so a cached document or a shared cache can use them in another R process.
#'
#'   What such a page still needs, because it is not hovercraft's markup:
#'   * a policy that has `default-src` or `img-src` must also allow `data:` images, or two small icons are not
#'     drawn: the lock before a reason (`when_disabled`) and the built-in icon of `marker = "icon"`. The words of the
#'     first still show; the marker has no words, so an icon marker is then invisible (an icon of your own, given as a
#'     tag, is not affected);
#'   * a `style` attribute written in markup, such as the width that [shiny::actionButton()] and [shiny::plotOutput()]
#'     write, is blocked by `style-src 'self'` whoever writes it. `style-src-attr 'unsafe-inline'` allows them, and
#'     nothing else, or the page can use classes and a style sheet instead.
#'
#' @family tooltips
#' @examples
#' use_hovercraft()
#' use_hovercraft(style = "modern")
#' use_hovercraft(style = tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff")))
#' use_hovercraft(style = tip_style("sober", theme = list("--hc-tip-radius" = "8px")))
#' use_hovercraft(max_pins = 3, keys = c(pin = FALSE))
#' use_hovercraft(
#'   labels = c(copy = "Copy code", close = "Dismiss", more_pinned = "Open to read more")
#' )
#' use_hovercraft(style = tip_toolbar(icons = list(pin = htmltools::tags$span("*"))))
#' @export
use_hovercraft <- function(style = NULL, max_pins = 1, keys = TRUE, labels = NULL) {
  # What was written: a value left out sends nothing, one that is written (even the default) is seen by the page.
  pins_given <- !missing(max_pins)
  keys_given <- !missing(keys)
  style <- as_style(style, "style")
  max_pins <- check_max_pins(max_pins)
  off <- check_keys(keys)
  labels <- check_labels(labels)
  page <- if (!is.null(style)) style_page_dependency(style, under = style_option_given())
  dependencies <- c(
    list(engine_dependency()),
    style_option_dependencies(),
    page,
    if (pins_given) list(max_pins_dependency(max_pins)),
    if (keys_given) list(keys_dependency(off)),
    if (!is.null(labels)) list(labels_dependency(labels)),
    list(runtime_dependency())
  )
  # A tag list, not a plain list: knitr prints a plain list as text and the page never gets the dependencies.
  unname(do.call(htmltools::tagList, dependencies))
}

# The engine's own two files; it starts and is told about templates by the runtime dependency.
engine_dependency <- function() {
  htmltools::htmlDependency(
    name = "hovercraft",
    version = engine_version(),
    src = "engine/www",
    package = "hovercraft",
    script = "tip.js",
    stylesheet = "tip.css"
  )
}

# The engine and the runtime, which every tag that has a tip attaches. The runtime comes last: it starts the engine and
# reads the data the other dependencies carry.
base_dependencies <- function(call = rlang::caller_env()) {
  c(list(engine_dependency()), style_option_dependencies(call), list(runtime_dependency()))
}

# What the runtime script (inst/runtime/runtime.js) and the Shiny layer (inst/runtime/shiny.js) are told, as one JSON
# object in a `<meta>` of the runtime dependency: the names they use. It is data, so a page whose policy allows no
# inline script runs the same files.
runtime_config <- function() {
  list(
    attributes = list(
      id = engine_attribute("id"),
      pins = engine_contract()$attributes$pins,
      pin = engine_attribute("pin"),
      keysOff = keys_off_attribute(),
      labels = labels_attribute(),
      icons = icons_attribute(),
      motion = motion_attribute_name(),
      placement = engine_attribute("placement"),
      disabled = disabled_attribute(),
      open = engine_contract()$attributes$open,
      events = shiny_attribute(),
      address = table_address_attribute(),
      kind = engine_attribute("kind"),
      more = engine_attribute("more"),
      moreTemplate = engine_attribute("more_template"),
      held = more_attribute("held"),
      heldTemplate = more_attribute("held-template")
    ),
    global = engine_names()$global,
    css = engine_names()$css,
    labels = as.list(label_defaults()),
    pinnedType = pinned_input_type(),
    parkClass = output_park_class(),
    statuses = as.list(badge_statuses),
    # The engine's `open` attribute holds the kind of tip that is open; tip.json lists "hint" first, then "pin".
    states = list(hint = engine_rules()$open$values[[1]], pin = engine_rules()$open$values[[2]]),
    events = list(
      hint = engine_contract()$events$hint$name,
      tip = engine_contract()$events$tip$name,
      copy = engine_contract()$events$copy$name
    ),
    messages = list(show = message_name("show"), hide = message_name("hide"), update = message_name("update"))
  )
}

# The runtime dependency. It comes after the engine and the dependencies that carry data, so tip_on() and the others add
# it last.
runtime_dependency <- function() {
  htmltools::htmlDependency(
    name = "hc-runtime",
    version = hovercraft_version(),
    src = "runtime",
    package = "hovercraft",
    script = c("shiny.js", "runtime.js"),
    stylesheet = c("shiny.css", "status.css"),
    meta = list("hc-config" = meta_value(runtime_config())),
    all_files = FALSE
  )
}
