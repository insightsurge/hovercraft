# The hovercraft tip engine is a JavaScript file and a stylesheet copied into inst/engine/www/ by tools/copy-engine.R,
# with engine.json beside it (not inside www/, so no page ever holds it), which records what was copied: the engine's
# version, commit and branch, each file's sha256 and the names the engine uses on the page. The rules it follows are in
# its page contract, tip.json, beside it. This file reads both, so nothing is typed twice: R reads the names and rules.

#' A file of the vendored engine in the installed package.
#' @noRd
engine_path <- function(...) {
  system.file("engine", ..., package = "hovercraft")
}

#' engine.json, the record of the copy.
#' @noRd
engine_info <- function() read_once("engine", engine_path("engine.json"))

#' The engine's version.
#' @noRd
engine_version <- function() engine_info()$engine

#' The names the engine uses on the page: its attribute, prefix, CSS class prefix and global.
#' @noRd
engine_names <- function() engine_info()$names

#' The engine's rules: its page contract, tip.json, which holds every setting, part and word R reads.
#' @noRd
engine_rules <- function() engine_contract()

#' The engine's page contract, tip.json: its preset names, the class pattern and the attribute names.
#' @noRd
engine_contract <- function() read_once("contract", engine_path("tip.json"))

#' The engine's attribute name for one of its keys (tip.json's `attributes`), such as "template", "record", "placement"
#' or "kind". Stops on a key the contract does not list.
#' @noRd
engine_attribute <- function(key) {
  attributes <- engine_contract()$attributes
  value <- if (is.character(key) && length(key) == 1L && !is.na(key)) attributes[[key]]
  if (is.null(value)) {
    hc_abort(
      c(
        paste0(
          "{.arg key} must be one of the engine's attribute keys, not ",
          "{.val {if (is.character(key) && length(key) == 1L) key else paste(deparse(key), collapse = ' ')}}."
        ),
        i = paste0("Known keys: ", paste0("{.val ", names(attributes), "}", collapse = ", "), ".")
      ),
      class = "hc_error_argument"
    )
  }
  value
}

#' The preset names the engine ships, from its page contract, and the word that turns an inherited preset off.
#' @noRd
preset_names <- function() unlist(engine_contract()$presets)

#' The word that turns an inherited preset off.
#' @noRd
preset_none <- function() engine_contract()$presets_none

#' A preset's own file, as the engine ships it: its label, its sentence and its roles for light and dark.
#' @noRd
preset_file <- function(name) jsonlite::read_json(engine_path("presets", paste0(name, ".json")))

# The size and motion settings of a tip: the engine's preset fields that a page or a tag may also set. Their names are
# the arguments of tip_style(); the range or the choices come from the engine's page contract, tip.json.
size_fields <- c("motion", "gap", "max_width", "pin_width", "more_height")

#' The contract's rule for one setting a page or a tag may set.
#' @noRd
size_field <- function(name) engine_contract()$presets_fields$fields[[name]]

#' inst/layers.json, the names hovercraft's own layers share between R, their scripts and their style sheets, read once.
#' @noRd
layer_lists <- function() read_once("layers", system.file("layers.json", package = "hovercraft"))

#' One of those names by its layer and key, with the engine's prefix. An unknown key is an error.
#' @noRd
layer_name <- function(layer, key) {
  sub("{p}", engine_names()$prefix, unlist(layer_lists()[[layer]]$names)[[key]], fixed = TRUE)
}

#' A JSON file of the package, read once and kept under `key`.
#' @noRd
read_once <- function(key, path) {
  if (is.null(package_state[[key]])) {
    package_state[[key]] <- jsonlite::read_json(path, simplifyVector = FALSE)
  }
  package_state[[key]]
}

#' The names of the engine's events the layers listen for, by the contract's key.
#' @noRd
event_config <- function(which = c("hint", "tip")) {
  lapply(stats::setNames(nm = which), function(event) engine_contract()$events[[event]]$name)
}
