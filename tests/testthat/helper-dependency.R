# What a generated dependency carries, read the way a page reads it: operations for the runtime script, as base64 of JSON in
# a <meta>. The CSS of a theme or a style is one of them.
dep_ops <- function(dep) {
  rawToChar(jsonlite::base64_dec(dep$meta[["hc-ops"]]))
}

# The operations that dependencies carry for the page, decoded and in one list: `deps` is one dependency or a list of them,
# and a dependency with no operations adds none.
ops_of <- function(deps) {
  if (inherits(deps, "html_dependency")) {
    deps <- list(deps)
  }
  unlist(
    lapply(Filter(function(dep) !is.null(dep$meta[["hc-ops"]]), deps), function(dep) {
      jsonlite::fromJSON(dep_ops(dep), simplifyVector = FALSE)
    }),
    recursive = FALSE
  )
}

# The CSS text that a dependency, or a list of them, carries, or "" when it carries none.
dep_css <- function(deps) {
  css <- Filter(function(op) identical(op$op, "css"), ops_of(deps))
  paste(vapply(css, function(op) op$text, ""), collapse = "\n")
}

# The name of a CSS variable the engine reads, `--<prefix>-<name>`: `variable("gap")` is the gap's.
variable <- function(name) paste0("--", sub("^data-", "", engine_names()$attribute), "-", name)

# The runtime dependency's configuration, as a list.
dep_config <- function(dep, name = "hc-config") {
  jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[[name]])), simplifyVector = FALSE)
}
