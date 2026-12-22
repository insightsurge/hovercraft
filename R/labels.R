# The words the page shows itself, and the one list of keys that names them. The engine has its own (copy, close, pin,
# "more when pinned" and the others, in `labels.defaults` of tip.json); hovercraft's own scripts add the "Less"
# button. A user changes any of them with `labels = ` on `use_hovercraft()` (the whole page) or
# `tip_on()` (one tip and what is inside it). R checks the keys and writes the words as data; the page script
# (inst/runtime/runtime.js) hands the engine's keys to the engine, which applies them to a tag and everything inside it,
# and answers the script of the "More" buttons for its own, the nearest scope winning.

# hovercraft's own words, which the engine knows nothing of.
own_labels <- function() c(less = "Less")

# Every key and its built-in word: the engine's, read from tip.json, then hovercraft's own. This is the only list.
label_defaults <- function() c(unlist(engine_rules()$labels$defaults), own_labels())

# The attribute that holds a scope's words as JSON, named after the engine's prefix like the other attributes of the
# package's own scripts.
labels_attribute <- function() paste0("data-", engine_names()$prefix, "-labels")

# What the help pages say about `labels`: every key with its built-in word, made from the list above so it cannot drift.
label_help <- function() {
  defaults <- label_defaults()
  paste0("`", names(defaults), "` (`", defaults, "`)", collapse = ", ")
}

# The words as a named list, or NULL for none. A named character vector, or a list of strings, whose names are keys of
# `label_defaults()`; a `{label}` in a word is left as written, because the engine fills it in.
check_labels <- function(labels, arg = "labels", call = rlang::caller_env()) {
  if (is.null(labels)) {
    return(NULL)
  }
  if (is.list(labels) && all(vapply(labels, function(x) is.character(x) && length(x) == 1L, TRUE))) {
    labels <- unlist(labels)
  }
  result <- checkmate::check_character(labels, any.missing = FALSE, min.chars = 1L, min.len = 1L, names = "unique")
  if (isTRUE(result) && !all(nzchar(trimws(labels)))) {
    result <- "Must not hold a blank word."
  }
  check_argument(
    result,
    arg,
    paste0(
      "Give a named character vector of words, such as {.code c(close = \"Dismiss\")}, with a different name for ",
      "each, or {.code NULL} for the built-in words."
    ),
    call
  )
  keys <- names(label_defaults())
  unknown <- setdiff(names(labels), keys)
  if (length(unknown)) {
    # The closest key, when one is a typo away: "clsoe" is "close".
    closest <- vapply(unknown, closest_label, "", keys = keys)
    guesses <- escape_braces(
      paste0("Did you mean \"", closest[nzchar(closest)], "\" for \"", unknown[nzchar(closest)], "\"?")
    )
    hc_abort(
      c(
        paste0(
          "{.arg ",
          arg,
          "} has ",
          if (length(unknown) > 1L) "keys that are not labels" else "a key that is not a label",
          ": {.val {unknown}}."
        ),
        stats::setNames(guesses, rep("i", length(guesses))),
        i = "The keys are {.val {keys}}."
      ),
      class = "hc_error_labels",
      call = call
    )
  }
  as.list(labels)
}

# The key nearest to `key` when it is at most two edits away, else "".
closest_label <- function(key, keys) {
  distance <- drop(utils::adist(key, keys))
  if (min(distance) <= 2) keys[[which.min(distance)]] else ""
}

# `use_hovercraft(labels = )` as a dependency of data, named by its words so that two calls with other words are two
# dependencies: the runtime script merges them in the order they come, a later word over an earlier one.
labels_dependency <- function(labels) {
  gen_dependency(
    paste0("hc-labels-", substr(rlang::hash(labels), 1L, 12L)),
    ops = list(list(op = "labels", labels = labels))
  )
}
