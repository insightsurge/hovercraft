# The engine's attribute names inside the text a test sends to a page. A test never types an attribute name: it writes
# `<attr:id>` (the key of tip.json's `attributes`) and this fills in the name the engine under test uses, so a selector
# such as "tr[<attr:id>]" or "getAttribute('<attr:open>')" follows the contract. `text` may be a vector.
with_attrs <- function(text) {
  keys <- unique(unlist(regmatches(text, gregexpr("<attr:[a-z_]+>", text)), use.names = FALSE))
  for (marker in keys) {
    text <- gsub(marker, engine_attribute(substr(marker, 7L, nchar(marker) - 1L)), text, fixed = TRUE)
  }
  text
}

# Tag attributes named by the engine's keys, for `tags$div(!!!attr_args(preset = "sober"))`: the names of the list
# are the contract's, so a test never types an attribute name.
attr_args <- function(...) {
  args <- list(...)
  stats::setNames(args, vapply(names(args), engine_attribute, ""))
}
