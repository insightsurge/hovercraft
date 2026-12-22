# Errors and warnings are classed, so a caller (and a test) can tell one kind from another. Every error also has the
# class `hc_error`, every warning `hc_warning`. `call` is the user-facing function. Data that goes into
# a message is substituted by cli (`{.val {x}}`), which keeps braces in it from being read again.

#' Stops with an error of the package's own: `class` plus `hc_error`.
#' @noRd
hc_abort <- function(message, class = NULL, ..., call = rlang::caller_env(), .envir = parent.frame()) {
  cli::cli_abort(message, class = c(class, "hc_error"), ..., call = call, .envir = .envir)
}

#' The message is given to rlang as a function, so cli formats it only when the warning is shown or read. `cli_warn()`
#' formats it before rlang decides whether a `.frequency = "once"` warning was shown already, and that cost (about 9 ms)
#' came with every `tip_on()` on a tag that cannot take focus. rlang still keeps the record of what was shown, so
#' `rlang::reset_warning_verbosity()` still makes a warning show again.
#' @noRd
hc_warn <- function(message, class = NULL, ..., call = rlang::caller_env(), .envir = parent.frame()) {
  force(message)
  rlang::warn(
    function(cnd, ...) cli::format_warning(message, .envir = .envir),
    class = c(class, "hc_warning"),
    ...,
    call = call,
    use_cli_format = FALSE
  )
}

#' The first `n` problems as bullets, and a line saying how many more there were.
#' @noRd
problem_bullets <- function(problems, n = 10L) {
  shown <- utils::head(problems, n)
  bullets <- stats::setNames(shown, rep("x", length(shown)))
  if (length(problems) > n) {
    bullets <- c(bullets, i = paste0("... and ", length(problems) - n, " more."))
  }
  bullets
}

#' "; did you mean ..." for a name that is close to one of `known`, else "".
#' @noRd
did_you_mean <- function(name, known) {
  # agrep() has an error of its own for an empty pattern.
  near <- if (nzchar(name)) agrep(name, known, max.distance = 2L, value = TRUE)
  if (length(near)) paste0(" Did you mean ", paste0("\"", near, "\"", collapse = " or "), "?") else ""
}

#' A wrong value as a message can print it: cli takes a vector, and for anything else the message names its class.
#' @noRd
said <- function(x) if (is.atomic(x) || is.vector(x)) x else class(x)[[1L]]

#' Braces in data doubled, so cli prints them as they are.
#' @noRd
escape_braces <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

#' `hc_abort()` for one family of errors: the wrapper it makes adds `family` to the class it is given.
#' @noRd
abort_as <- function(family) {
  function(message, ..., class = NULL, call, .envir = parent.frame()) {
    hc_abort(message, class = c(class, family), ..., call = call, .envir = .envir)
  }
}

#' `hc_abort()` for the errors of a style, with the class `hc_error_style`.
#' @noRd
style_abort <- abort_as("hc_error_style")

#' `hc_abort()` for the errors of a theme, with the class `hc_error_theme`.
#' @noRd
theme_abort <- abort_as("hc_error_theme")

#' `hc_abort()` for the errors of a marker, with the class `hc_error_marker`.
#' @noRd
marker_abort <- abort_as("hc_error_marker")

#' `hc_abort()` for the errors of a table, with the class `hc_error_table`.
#' @noRd
check_table_error <- abort_as("hc_error_table")
