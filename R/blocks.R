# The blocks a template is made of. Each is a small classed list, `{ type, ... }` in the engine's words, checked when
# it is made: the arguments, then the placeholders in its text. The block types and what they take are the engine's
# (tip.json), so a plain `list(type = "text", text = "...")` is accepted too (see tip_template()) and checked the
# same way.

tip_block <- function(type, ...) {
  fields <- list(...)
  structure(c(list(type = type), fields[!vapply(fields, is.null, logical(1))]), class = "hc_block")
}

#' Blocks for a tip's template
#'
#' The parts a template is made of. `tip_title()` is the first line, with a small line above and below it if you like,
#' `tip_text()` a paragraph of markdown,
#' `tip_badge()` a short label, `tip_fields()` a list of label and value pairs, and `tip_code()` a piece of code shown
#' as text. Text and values may hold placeholders, `{{ field }}` or `{{ field | number:2 }}`, filled from the record of
#' the item the tip belongs to. A placeholder names one field, matched exactly (dots and spaces allowed), and takes one
#' filter at most: `number` (digits after the point, rounded as R does) or `percent` (the value times 100, then digits,
#' then a percent sign). A value that is missing or blank shows a dash. There is no way to write a literal `{{` yet.
#'
#' @param text One string, with placeholders if you like, or HTML you mark yourself (see "HTML" below). In `tip_text()`
#'   a string is markdown (strong, emphasis, code, links, short lists), and a value put in by a placeholder is never
#'   read as markdown.
#' @param status What the badge says about its item, or `NULL` for a plain badge: one of `"success"`, `"warning"`,
#'   `"danger"` or `"info"`, the words bslib uses, or a placeholder such as `"{{ tone }}"` filled from the record. Any
#'   other fixed word is an error. When filled from a record, one of the four words colours the badge and any other
#'   value shows a plain badge. The badge is coloured from the page's Bootstrap colours for that status (with plain
#'   colours on a page without Bootstrap), and its text should say the same thing, because colour alone is not enough. A
#'   block written as a plain list, `list(type = "badge", text = "a", tone = "info")`, uses the engine's name for it,
#'   `tone`, with the same rule.
#' @param ... Named strings for `tip_fields()`: each name is a label (plain text) and each value a string that may hold
#'   placeholders, as in `tip_fields(Records = "{{ records | number:0 }}")`. Labels and values are plain words, never
#'   HTML.
#' @param kicker,meta One string each, plain words with placeholders if you like, or `NULL` (the default). `kicker` is a
#'   small line above the title, such as the area a figure belongs to, and `meta` a small line under it, such as when it
#'   was updated. Both are drawn quieter than the title; [tip_theme()] styles them by their names. Neither goes beside a
#'   `text` given as HTML.
#' @param icon An icon shown before the title, as `tip_toolbar(icons = )` takes icons: an icon tag such as
#'   `bsicons::bs_icon("graph-up")` or `fontawesome::fa()`, or HTML/SVG markup; `FALSE` for no title icon (overriding
#'   the icon of a preset such as `"terminal"`); or `NULL` (the default) to leave what the preset, page or tag gives.
#'   The hovercraft tip engine takes the title icon on the tip's tag rather than inside the title block, so R lifts it
#'   onto the tag when a template is used in [tip_on()], [tip_define()] (when defined before use) or [tip_table()].
#'   The icon is left out, without a warning, in a template used for a `more` tip, in `tip_update()`, and in
#'   `tip_on(template = "name")` when `tip_define()` runs after it. Only one `tip_title()` in a template may set
#'   `icon`. An icon is drawn as given: never build one from a reader's
#'   input. Not taken beside a `text` given as HTML.
#' @param field One string: the name of the record field that holds the code. The code is shown as text, never run,
#'   and never filled in by placeholders.
#' @param language One string naming the code's language, or `NULL`.
#' @param copy `TRUE` asks for a Copy button under the code, which lives in a tip that stays open: give the tag that has
#'   this template `pin = TRUE` or `pin = "click"` in [tip_on()], or the button never shows. The button copies the code
#'   as text, also on a page that is not served over https (where the browser's clipboard is closed to a page, the
#'   copy is done the older way), and says "Copied" or "Copy failed" beside the button. With `events = "copy"` in
#'   [tip_on()], the server reads each press as `input$<id>_copy`.
#'
#' @section HTML:
#' `r lifecycle::badge("experimental")`
#' `tip_text()`, `tip_title()` and `tip_badge()` also take HTML you mark yourself: a tag such as `tags$b("Saved")`, a
#' tag list, or `htmltools::HTML()` text. It is drawn as HTML, in the look of the block, so the page's theme styles it,
#' and in a hint as in a pinned tip. A plain string stays markdown. The dependencies of the tags (a style sheet they
#' need) reach the page with the tip, from [tip_on()], [tip_define()], [tip_table()] and [tip_update()]; as for any
#' Shiny output, a dependency whose name is already on the page keeps the version loaded first. Content for the page
#' head (`tags$head()`, `singleton()`) is not put in a tip, and warns.
#'
#' **HTML is drawn as you give it.** Only the values a record fills through `{{ field }}` are escaped. Never wrap what
#' a reader typed (`input$x`) or a value from data in `HTML()`, or `paste0()` it into a tag: give it as a record value
#' instead, filled through a placeholder.
#'
#' Placeholders in HTML are filled from the record in the text between the tags only, and as text: a value that holds
#' `<script>` or `<img>` shows those characters, and nothing in it runs. HTML with placeholders needs a `record` that
#' holds their fields, as a template does; without one it stops with an error. A placeholder inside an attribute, such
#' as `href = "/teams/{{ team }}"`, is not filled and warns; the text of `<script>`, `<style>` and `<textarea>` is not
#' filled either. A `<script>` in your HTML does not run; an `onclick` you write does, as it would anywhere on the page.
#' Shiny inputs and outputs in the HTML are not bound: a live output in a tip is [tip_output()].
#'
#' `tip_title()` given HTML takes the look of a title, while the tip's heading for a screen reader still comes from a
#' plain title. A badge whose text is HTML takes a fixed `status`. In a hint, links and buttons in the HTML cannot be
#' reached: pin the tip to use them. HTML words give a tag no `aria-label`, as a template does: a button with no words
#' of its own needs one you write. As a plain list, the block is `list(type = "html", html = "<b>{{ team }}</b>", as =
#' "text")`, with `as` one of `"text"`, `"title"` and `"badge"`.
#'
#' @returns A block, to give to [tip_template()].
#' @family tooltips
#' @examples
#' tip_title("{{ label }}")
#' tip_title("{{ label }}", kicker = "{{ area }}", meta = "Updated {{ updated }}")
#' tip_title("{{ label }}", icon = htmltools::tags$span("*"))
#' tip_title("{{ label }}", icon = FALSE)
#' tip_text("**{{ differences | number:0 }}** differences")
#' tip_text(htmltools::tags$b("{{ label }}", style = "color: teal"))
#' tip_badge("{{ status }}", status = "warning")
#' tip_fields(Records = "{{ records | number:0 }}", Files = "{{ files }}")
#' tip_code("sql", language = "sql")
#' @name tip_blocks
NULL

#' @rdname tip_blocks
#' @export
tip_title <- function(text, kicker = NULL, meta = NULL, icon = NULL) {
  tip_arg_string(kicker, "kicker", null_ok = TRUE)
  tip_arg_string(meta, "meta", null_ok = TRUE)
  title_icon <- tip_check_title_icon(icon, "icon")
  blank <- c(kicker = !is.null(kicker) && !nzchar(trimws(kicker)), meta = !is.null(meta) && !nzchar(trimws(meta)))
  if (any(blank)) {
    tip_abort(
      c("{.arg {names(which(blank))[[1]]}} is blank.", i = "Give the words, or {.code NULL} for no line."),
      class = "hc_error_argument"
    )
  }
  if (tip_is_html(text)) {
    if (!is.null(kicker) || !is.null(meta) || !is.null(icon)) {
      tip_abort(
        c(
          "A title given as HTML takes no {.arg kicker}, {.arg meta} or {.arg icon}.",
          i = "Give the title as a plain string, or put those lines and icon in the HTML."
        ),
        class = "hc_error_argument"
      )
    }
    return(tip_html_block(text, as = "title", what = "The HTML of `tip_title()`"))
  }
  tip_arg_string(text, "text")
  tip_check_text(text, "The text of `tip_title()`")
  if (!is.null(kicker)) {
    tip_check_text(kicker, "The `kicker` of `tip_title()`")
  }
  if (!is.null(meta)) {
    tip_check_text(meta, "The `meta` of `tip_title()`")
  }
  block <- tip_block("title", text = text, kicker = kicker, meta = meta)
  if (!is.null(title_icon)) {
    attr(block, "icon") <- title_icon
  }
  block
}

#' @rdname tip_blocks
#' @export
tip_text <- function(text) {
  if (tip_is_html(text)) {
    return(tip_html_block(text, as = "text", what = "The HTML of `tip_text()`"))
  }
  tip_arg_string(text, "text")
  tip_check_text(text, "The text of `tip_text()`")
  tip_block("text", text = text)
}

#' @rdname tip_blocks
#' @export
tip_badge <- function(text, status = NULL) {
  if (!tip_is_html(text)) {
    tip_arg_string(text, "text")
  }
  tip_arg_string(status, "status", null_ok = TRUE)
  tip_check_status(status)
  if (tip_is_html(text)) {
    if (tip_status_has_placeholder(status)) {
      tip_abort(
        c(
          "A badge whose text is HTML takes a fixed {.arg status}, not one from the record.",
          i = "Give one of the four words, or give the text as a plain string."
        ),
        class = "hc_error_argument"
      )
    }
    return(tip_html_block(text, as = "badge", tone = status, what = "The HTML of `tip_badge()`"))
  }
  tip_check_text(text, "The text of `tip_badge()`")
  # The engine's badge calls this field `tone`.
  tip_block("badge", text = text, tone = status)
}

#' @rdname tip_blocks
#' @export
tip_fields <- function(...) {
  pairs <- list(...)
  tip_arg_list(
    pairs,
    "...",
    min.len = 1L,
    fix = "Give each value a label: {.code tip_fields(Label = \"{{{{ field }}}}\")}."
  )
  for (label in names(pairs)) {
    if (tip_is_html(pairs[[label]])) {
      tip_abort(
        c(
          "The value of {.val {label}} in {.fn tip_fields} is HTML, and a field value is plain words.",
          i = "Give the words as a string, or put the HTML in a {.fn tip_text} block of the template."
        ),
        class = "hc_error_argument"
      )
    }
    tip_arg_string(pairs[[label]], label)
    tip_check_text(pairs[[label]], sprintf("The value of \"%s\" in `tip_fields()`", label))
    if (grepl(tip_rules()$placeholder$open, label, fixed = TRUE)) {
      tip_warn(
        c(
          "The label {.val {label}} in {.fn tip_fields} holds a placeholder mark.",
          i = "Labels are plain text; only the values are filled in."
        ),
        class = "hc_warning_label"
      )
    }
  }
  tip_block(
    "fields",
    fields = unname(Map(function(label, value) list(label = label, value = value), names(pairs), pairs))
  )
}

#' @rdname tip_blocks
#' @export
tip_code <- function(field, language = NULL, copy = FALSE) {
  tip_arg_string(field, "field")
  tip_arg_string(language, "language", null_ok = TRUE)
  tip_arg_flag(copy, "copy")
  tip_block("code", field = field, language = language, copy = if (copy) TRUE)
}

#' @export
print.hc_block <- function(x, ...) {
  cli::cat_line("<tip block: ", x$type, ">")
  invisible(x)
}
