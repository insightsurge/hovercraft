#' hovercraft: tips for Shiny apps and Quarto pages
#'
#' Put a tip on any HTML tag. The tip is plain text, or a named template filled from the values of one item, such as a
#' row of a table. Start with [tip_on()]; name templates with [tip_define()] and build
#' them with [tip_template()] and the block functions ([tip_title()] and friends). The tips are drawn by one small
#' JavaScript file that ships with the package, so nothing needs installing in the browser.
#'
#' @section Stable and experimental:
#' Stable in 0.1.x: [tip_on()] with `text`, `template`, `record`, `placement`, `id`, `pin` (one
#' pinned tip at a time), `more` and a preset name as `style`; [use_hovercraft()] with a preset name and `max_pins`;
#' [tip_presets()]; [tip_template()], [tip_define()], [tip_title()], [tip_text()], [tip_badge()], [tip_fields()] and
#' [tip_code()]; [tip_show()], [tip_hide()], [tip_update()] and [tip_output()] (arguments may be added later; the
#' current ones do not change). The names of the inputs (`_hint`, `_pin`, `_pinned`, `_copy`, `_retry`) do not change.
#'
#' `r lifecycle::badge("experimental")` and free to change: [tip_table()] and [tip_spec()]; `events` and the fields of
#' the input values; `when_disabled`; `focusable` of [tip_on()]; [tip_style()], [tip_theme()], [tip_motion()],
#' [tip_toolbar()], [tip_join()] and [tip_marker()], and `style` or `marker` given those objects; [tip_more()]; `keys`
#' of [use_hovercraft()]; and [hovercraft_book()].
#'
#' @section Known limits:
#' Each is also on the page of the function it belongs to. Server calls reach only tags that are on the page and drawn
#' at that moment. A pin closes when its item is removed or hidden by a tab, a conditional panel or a sidebar, and a
#' `DT` table in server mode has only the rows of the current page on the screen. The inputs are `NULL` until their
#' first event. A page without Shiny (R Markdown, Quarto, a static page) has no inputs, server calls or live outputs.
#' On a viewport narrower than 600 pixels the engine keeps one pin at a time. A tag inside
#' `bslib::tooltip()` or `bslib::popover()` keeps the tip that bslib draws. Reconnecting an app is untested.
#'
#' @keywords internal
"_PACKAGE"

#' Options for the whole R session
#'
#' hovercraft reads two R options. Each is set with [options()] and lasts until it is changed or the R session ends.
#' Everything else about a page (its look, how many pins, its keys and its words) is an argument of
#' [use_hovercraft()].
#'
#' * `hovercraft.style` is the look of the tips on every page. It takes what `style` of [use_hovercraft()] takes: a
#'   preset name, a [tip_style()] or one part of a style. The default, `NULL`, gives no look of its own. It is
#'   `r lifecycle::badge("experimental")`.
#' * `hovercraft.contrast_warnings` says whether colours that are hard to read give a warning: `TRUE`, the default, or
#'   `FALSE`.
#'
#' @section `hovercraft.style`:
#' It is read when [use_hovercraft()], [tip_on()] or [tip_table()] is called, so set it before the UI is built: at the
#' top of `app.R`, in `global.R`, or in the first chunk of a document. A value that is no style stops the first of those
#' calls with an error that names the option.
#'
#' Use the option to give every page of an app, or several apps run in one session, one look with no call in their UI.
#' Use `use_hovercraft(style = )` for the look of one page: it is written in that page's own code, so the page looks the
#' same in any session. With both, the page's call beats the option part by part, and a tag's own `style` beats both;
#' see "A style for every page" in [use_hovercraft()].
#'
#' @section `hovercraft.contrast_warnings`:
#' It is read each time colours are measured: when a [tip_theme()], [tip_style()] or [tip_join()] is made, and when a
#' style reaches a tip. `FALSE` turns off every contrast warning of the session, not the colours. A value that is not
#' `TRUE` or `FALSE` warns once and counts as `TRUE`. [use_hovercraft()] has no argument for it. To silence one call
#' only, muffle its warning, of the class `hc_warning_contrast`; [tip_theme()] shows how.
#'
#' @name hovercraft-options
#' @aliases hovercraft.style hovercraft.contrast_warnings
#' @family tooltips
#' @examples
#' old <- options(
#'   hovercraft.style = tip_style("sober", gap = 10),
#'   hovercraft.contrast_warnings = FALSE
#' )
#' tip_on(htmltools::tags$button("Run"), "Runs the checks.")
#' options(old)
NULL

# Shiny reads the `_pinned` input of a table through a handler of its own type (see `pinned_input_type()`). It is
# registered now when Shiny is already loaded, and when Shiny loads if it comes later.
register_with_shiny <- function() {
  hook <- packageEvent("shiny", "onLoad")
  ours <- function(f) isTRUE(attr(f, "hovercraft"))
  # One hook of ours, however often the package is loaded (pkgload loads it again): the old one goes, the new one stays.
  setHook(hook, Filter(Negate(ours), getHook(hook)), "replace")
  setHook(hook, structure(function(...) register_pinned_input(), hovercraft = TRUE))
  if (isNamespaceLoaded("shiny")) {
    register_pinned_input()
  }
  invisible()
}

# nocov start: runs when the package loads, before the tests (and their coverage) begin; the function it calls is tested
.onLoad <- function(libname, pkgname) register_with_shiny()
# nocov end
